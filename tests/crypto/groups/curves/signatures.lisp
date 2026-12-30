;;;; Ed25519 against RFC 8032, Wycheproof, OpenSSL and forged signatures.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../../vectors.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../../json_vectors.lisp" *load-truename*))
(require :edwards-25519 (merge-pathnames "../../models/edwards_25519.lisp" *load-truename*))
(require :edwards-comb (merge-pathnames "../../models/edwards_comb.lisp" *load-truename*))
(require :ed-25519 (merge-pathnames "../../models/ed_25519.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :openssl-curve-25519
         (merge-pathnames "../../models/openssl_curve_25519.lisp" *load-truename*))
(require :curve-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :curve-signatures
  (:use :cl :octets :questions :groups :vectors :json-vectors :edwards-25519 :edwards-comb
        :ed-25519 :seeded-random :openssl-curve-25519 :curve-works)
  (:export #:list-published-signatures #:list-drawn-signatures #:list-refused-signatures
           #:list-wycheproof-signatures #:list-signature-secrets #:list-signature-leftovers))

(in-package :curve-signatures)

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun mark-good (signature)
  "An answer with a yes in front."
  (join-octets *yes* signature))

(defun ask-about-published (block)
  (let ((name (format nil "RFC 8032 ~A" (find-field block "section")))
        (seed (find-octets block "secret"))
        (public (find-octets block "public"))
        (message (find-octets block "message"))
        (signature (find-octets block "signature")))
    (list* (make-question (format nil "~A key" name) +make-signing-key+ (list seed) public)
           (make-question (format nil "~A sign" name)
                          +sign-without-random+ (list seed message) (mark-good signature))
           (make-question (format nil "~A verify" name)
                          +verify+ (list public message signature) *yes*)
           (loop for size in '(1 64 200)
                 collect (make-question (format nil "~A in pieces of ~D" name size)
                                        +verify-pieces+
                                        (list public message signature (vector size))
                                        *yes*)))))

(defun list-published-signatures ()
  (mapcan #'ask-about-published (find-blocks "rfc_8032.txt")))

(defun check-model (test is-good)
  "Stops when the model disagrees with a test that leaves no choice."
  (let ((result (find-member test "result")))
    (assert (or (string= result "acceptable")
                (eq is-good (string= result "valid")))
            () "the model of Ed25519 is wrong about ~D" (find-member test "tcId"))))

(defun list-wycheproof-signatures ()
  (loop for (group test) in (list-wycheproof "ed25519_test.json")
        for fields = (list (find-hex group "publicKey" "pk")
                           (find-hex test "msg")
                           (find-hex test "sig"))
        for is-good = (and (apply #'is-signature-right fields) t)
        do (check-model test is-good)
        collect (make-question (format nil "Wycheproof Ed25519 ~D ~A"
                                       (find-member test "tcId") (find-member test "result"))
                               +verify+ fields (if is-good *yes* *no*))))

(defun list-drawn-signatures (source)
  (loop for index below 8
        for seed = (draw-bytes source 32)
        for message = (draw-bytes source (draw-below source 300))
        for signature = (sign-ed-25519 seed message)
        for extra = (draw-bytes source 32)
        for hedged = (nth-value 1 (sign-message seed message extra))
        do (assert (is-signature-right (find-ed-25519-key seed) message hedged))
           (assert (not (equalp hedged signature)))
        collect (make-question (format nil "random Ed25519 ~D" index)
                               +sign-without-random+ (list seed message) (mark-good signature))
        collect (make-question (format nil "hedged Ed25519 ~D" index)
                               +sign+ (list seed message extra) (mark-good hedged))))

(defstruct signed
  "A right signature, from which the wrong ones are made."
  seed message public signature)

(defun sign-example ()
  (let ((seed (make-range 32))
        (message (encode-text "a message")))
    (multiple-value-bind (public signature) (sign-message seed message)
      (make-signed :seed seed :message message :public public :signature signature))))

(defun signed-commitment (signed)
  (subseq (signed-signature signed) 0 32))

(defun signed-scalar (signed)
  (read-little (subseq (signed-signature signed) 32)))

(defun refuse (name public message signature)
  (assert (not (is-signature-right public message signature)) () "the model accepts ~A" name)

  (make-question (format nil "refuse ~A" name) +verify+ (list public message signature) *no*))

(defun refuse-parts (signed name commitment scalar)
  "The message and the key stay, and the signature gets these two halves."
  (refuse name (signed-public signed) (signed-message signed)
          (join-octets commitment (write-little scalar 32))))

(defun list-changed-questions (signed)
  (let ((public (signed-public signed))
        (message (signed-message signed))
        (signature (signed-signature signed)))
    (list (make-question "accept the good one" +verify+ (list public message signature) *yes*)
          (refuse "another message" public (encode-text "a massage") signature)
          (refuse "another key" (find-ed-25519-key (make-octets 32)) message signature))))

(defun list-changed-bits (signed)
  (loop with commitment = (signed-commitment signed)
        with scalar = (signed-scalar signed)
        for bit in '(0 100 254 255)
        collect (refuse-parts signed (format nil "bit ~D of R" bit)
                              (flip-bit commitment bit) scalar)
        collect (refuse-parts signed (format nil "bit ~D of S" bit)
                              commitment (logxor scalar (ash 1 bit)))))

(defun list-wrong-scalars (signed)
  (let ((commitment (signed-commitment signed))
        (scalar (signed-scalar signed)))
    (append (loop for factor from 1 below 16
                  collect (refuse-parts signed (format nil "S plus ~D orders" factor)
                                        commitment (+ scalar (* factor *order*))))
            (loop for wrong in (list *order* (1- *order*) 0 (1- (expt 2 256)))
                  collect (refuse-parts signed (format nil "S of ~(~X~)" wrong)
                                        commitment wrong)))))

(defun list-wrong-sizes (signed)
  (loop with longest = (join-octets (signed-signature signed) (make-octets 64))
        for size in '(0 1 32 63 65 128)
        collect (refuse (format nil "~D bytes" size)
                        (signed-public signed) (signed-message signed)
                        (subseq longest 0 size))))

(defun list-refused-pieces (signed)
  "Wrong signatures over messages that come in pieces of four bytes."
  (let* ((public (signed-public signed))
         (message (signed-message signed))
         (good (signed-signature signed))
         (scalar (+ (signed-scalar signed) *order*))
         (too-large (join-octets (signed-commitment signed) (write-little scalar 32))))
    (loop for fields in (list (list public (encode-text "a massage") good)
                              (list public message (subseq good 0 63))
                              (list public message #())
                              (list public message (join-octets good #(0)))
                              (list (encode-point (first *small-points*)) message good)
                              (list public message too-large))
          for index from 0
          collect (make-question (format nil "refuse ~D in pieces" index)
                                 +verify-pieces+ (append fields (list #(4))) *no*))))

(defun list-low-commitments (signed)
  "Signatures that fit the equation for a commitment that anybody can take."
  (loop with secret-scalar = (find-secret-scalar (signed-seed signed))
        with public = (signed-public signed)
        for (name number) in `(("neutral" 1) ("half turn" ,(1- *prime*)))
        for commitment = (write-little number 32)
        append (loop for index below 8
                     for text = (encode-text (format nil "message ~D" index))
                     for challenge = (make-challenge commitment public text)
                     for answer = (mod (* challenge secret-scalar) *order*)
                     collect (refuse (format nil "~A R ~D" name index)
                                     public text
                                     (join-octets commitment (write-little answer 32))))))

(defun list-small-forgeries (name point message)
  "Signatures that fit the equation for a key of small order."
  (loop with public = (encode-point point)
        for answer below 4
        for product = (multiply-point answer *base*)
        append (loop for shift in *small-points*
                     for commitment = (encode-point (add-points product shift))
                     for forged = (join-octets commitment (write-little answer 32))
                     when (is-equation-right point public message forged)
                       collect (refuse name public message forged))))

(defun list-small-keys (signed)
  (loop for point in *small-points*
        for index from 0
        append (list-small-forgeries (format nil "small key ~D" index)
                                     point (signed-message signed))))

(defun list-refused-signatures ()
  (let ((signed (sign-example)))
    (append (list-changed-questions signed)
            (list-changed-bits signed)
            (list-wrong-scalars signed)
            (list-wrong-sizes signed)
            (list-refused-pieces signed)
            (list-low-commitments signed)
            (list-small-keys signed))))

(defun list-signature-secrets ()
  (list (make-secret "Ed25519::make_key"
                     (lambda (filling)
                       (make-probe +make-signing-key+ (make-filling 32 filling)))
                     :fillings 3)
        (make-secret "Ed25519::sign"
                     (lambda (filling)
                       (make-probe +sign+
                                   (make-filling 32 filling)
                                   (make-filling 100 filling)
                                   (make-filling 32 (- 5 filling))))
                     :fillings 2)))

(defun list-key-parts (seed)
  (list (cons "seed" seed)
        (cons "digest of the seed" (hash-parts seed))
        (cons "scalar" (write-little (find-secret-scalar seed) 32))))

(defun list-nonce-parts (seed message extra)
  "What a signature must not leave of its nonce."
  (multiple-value-bind (public signature) (sign-message seed message extra)
    (let* ((digest (hash-parts (find-prefix seed extra) message))
           (nonce (mod (read-little digest) *order*))
           (challenge (make-challenge (subseq signature 0 32) public message))
           (sum (+ nonce (* challenge (find-secret-scalar seed)))))
      (list (cons "hash for the nonce" digest)
            (cons "nonce" (write-little nonce 32))
            (cons "z of the nonce point" (find-last-divisor nonce))
            (cons "nonce plus product" (write-little sum 64))))))

(defun list-extra-parts (seed extra)
  (list (cons "random bytes" extra)
        (cons "mixed prefix" (hash-parts (find-prefix seed) extra))))

(defun list-signature-leftovers (seed extra)
  (let ((message (encode-text "a message that is not secret"))
        (parts (list-key-parts seed)))
    (list (make-leftover "Ed25519::make_key alone"
                         (make-probe +make-signing-key-alone+ seed) parts)
          (make-leftover "Ed25519::make_random_bytes alone"
                         (make-probe +make-random-octets-alone+ extra)
                         (list (cons "random bytes" extra)))
          (make-leftover "Ed25519::make_key" (make-probe +make-signing-key+ seed) parts)
          (make-leftover "Ed25519::sign"
                         (make-probe +sign+ seed message extra)
                         (append parts
                                 (list-nonce-parts seed message extra)
                                 (list-extra-parts seed extra))
                         "encode_multiple" "write_signature")
          (make-leftover "Ed25519::sign_without_random"
                         (make-probe +sign-without-random+ seed message)
                         (append parts (list-nonce-parts seed message nil))
                         "encode_multiple" "write_signature"))))

(provide :curve-signatures)
