;;;; ChaCha20-Poly1305 against Wycheproof and OpenSSL, and sums at an edge of Poly1305.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../json_vectors.lisp" *load-truename*))
(require :modular (merge-pathnames "../models/modular.lisp" *load-truename*))
(require :poly-1305 (merge-pathnames "../models/poly_1305.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))

(defpackage :sealing-group
  (:use :cl :octets :questions :groups :json-vectors :modular :poly-1305 :seeded-random
        :openssl-ciphers))

(in-package :sealing-group)

(defconstant +seal+ 1)
(defconstant +open+ 2)
(defconstant +compare+ 3)

(defparameter *nonce* (encode-text "nonce nonce "))
(defparameter *extra* (encode-text "extra"))

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun ask-about-test (test)
  "A valid test goes both ways, and any other must be refused."
  (destructuring-bind (key nonce extra message sealed tag)
      (loop for name in '("key" "iv" "aad" "msg" "ct" "tag")
            collect (find-hex test name))
    (let ((title (format nil "Wycheproof ChaCha20-Poly1305 ~D" (find-member test "tcId")))
          (opening (list key nonce extra sealed tag)))
      (if (string= (find-member test "result") "valid")
          (list (make-question (format nil "~A seal" title)
                               +seal+ (list key nonce extra message) (join-octets sealed tag))
                (make-question (format nil "~A open" title)
                               +open+ opening (join-octets message *yes*)))
          (list (make-question (format nil "~A refuse" title)
                               +open+ opening (join-octets sealed *no*)))))))

(defun list-wycheproof-seals ()
  (loop for (group test) in (list-wycheproof "chacha20_poly1305_test.json")
        when (and (= (find-member group "ivSize") 96) (= (find-member group "keySize") 256))
          append (ask-about-test test)))

(defun make-stream-of (key nonce size)
  "The key stream from block 0 on."
  (encrypt-octets "ChaCha20" key (join-octets (make-octets 4) nonce) (make-octets size)))

(defun find-factor (stream)
  "The factor r of Poly1305, from the first bytes of block 0."
  (logand (read-little (subseq stream 0 16)) +factor-mask+))

(defparameter *sums*
  (append (loop for number below 6
                collect number)
          (loop for less from 1 below 6
                collect (- +prime+ less))
          (loop for times in '(1 2 3)
                collect (* times (expt 2 128))
                collect (1- (* times (expt 2 128))))
          (loop for high in '(0 1 2)
                append (loop for low in (list 6 7 (expt 2 31) (1- (expt 2 32)))
                             collect (+ (* high (expt 2 32)) low))))
  "Sums before the last subtraction that need care.")

(defun find-text-with-sum (source factor wanted)
  "Two sealed blocks after which the sum of Poly1305 is wanted, or nil when none was found."
  (let* ((inverse (invert-modulo factor +prime+))
         (sizes (logior (ash 32 64) (ash 1 128)))
         (before (* (- (* wanted inverse) sizes) inverse)))
    (loop repeat 64
          for first = (draw-bytes source 16)
          for start = (* (+ (read-little first) (expt 2 128)) factor)
          for block = (- (mod (- before start) +prime+) (expt 2 128))
          when (< -1 block (expt 2 128))
            return (join-octets first (write-little block 16)))))

(defun list-edge-sums ()
  (loop with source = (make-chance 1305)
        for wanted in (loop repeat 5
                            append *sums*)
        for key = (draw-bytes source 32)
        for nonce = (draw-bytes source 12)
        for stream = (make-stream-of key nonce 96)
        for sealed = (find-text-with-sum source (find-factor stream) wanted)
        for message = (and sealed (xor-octets sealed (subseq stream 64)))
        when message
          collect (make-question (format nil "sum 0x~(~X~)" wanted)
                                 +seal+
                                 (list key nonce #() message)
                                 (seal-message "ChaCha20-Poly1305" key nonce #() message))))

(defun ask-for-changed-octets (source octets)
  "The same list with one bit changed in each of its bytes."
  (loop with size = (length octets)
        for place below size
        for other = (flip-bit octets (+ (* 8 place) (draw-below source 8)))
        collect (make-question (format nil "equal ~D but byte ~D" size place)
                               +compare+ (list octets other) *no*)))

(defun ask-for-other-sizes (octets)
  (loop with size = (length octets)
        for (name other) in `(("longer" ,(join-octets octets #(0)))
                              ("shorter" ,(subseq octets 0 (max 0 (1- size))))
                              ("empty" ,(octets)))
        unless (equalp other octets)
          collect (make-question (format nil "equal ~D and ~A" size name)
                                 +compare+ (list octets other) *no*)
          and collect (make-question (format nil "equal ~A and ~D" name size)
                                     +compare+ (list other octets) *no*)))

(defun list-equal-lists ()
  "Secrets::is_equal on lists that are the same, differ in one bit, or differ in length."
  (let ((source (make-chance 3)))
    (append (loop for size in '(0 1 4 16 32 65)
                  for octets = (draw-bytes source size)
                  collect (make-question (format nil "equal ~D" size)
                                         +compare+ (list octets octets) *yes*)
                  append (ask-for-changed-octets source octets)
                  append (ask-for-other-sizes octets))
            (list (make-question "equal with two changes that cancel"
                                 +compare+ (list (octets 1 2) (octets 2 1)) *no*)))))

(defun list-questions ()
  (append (list-wycheproof-seals)
          (list-edge-sums)
          (list-equal-lists)))

(defun list-secrets ()
  (list (make-secret "ChaCha20-Poly1305 seal"
                     (lambda (filling)
                       (make-probe +seal+
                                   (make-filling 32 filling) *nonce* *extra*
                                   (make-filling 100 filling))))
        (make-secret "Secrets::is_equal"
                     (lambda (filling)
                       (make-probe +compare+ (make-filling 32 filling) (make-octets 32))))
        (make-secret "ChaCha20-Poly1305 refuse"
                     (lambda (filling)
                       (make-probe +open+
                                   (make-filling 32 filling) *nonce* *extra*
                                   (make-octets 100 (char-code #\s))
                                   (make-octets 16 (char-code #\t)))))))

(defun list-factor-words (factor)
  "Each word of r, and a quarter more than each word."
  (loop for index below 4
        for word = (ldb (byte 32 (* 32 index)) factor)
        collect (cons (format nil "r word ~D" index) (write-little word 4))
        collect (cons (format nil "folded r word ~D" index)
                      (write-little (+ word (ash word -2)) 4))))

(defun list-one-time-parts (key)
  (let* ((block (make-stream-of key *nonce* 64))
         (factor (find-factor block)))
    (list* (cons "block 0" block)
           (cons "r" (write-little factor 16))
           (list-factor-words factor))))

(defun list-leftovers (mark)
  (let* ((key (funcall mark 32 3))
         (message (funcall mark 100 4))
         (whole (seal-message "ChaCha20-Poly1305" key *nonce* *extra* message))
         (sealed (subseq whole 0 100))
         (tag (subseq whole 100))
         (parts (list* (cons "key" key) (cons "message" message) (list-one-time-parts key)))
         (functions '("make_tag" "apply" "seal" "open")))
    (flet ((make (name question hidden)
             (apply #'make-leftover name question hidden functions)))
      (list (make "ChaCha20-Poly1305 seal"
                  (make-probe +seal+ key *nonce* *extra* message)
                  parts)
            (make "ChaCha20-Poly1305 open"
                  (make-probe +open+ key *nonce* *extra* sealed tag)
                  parts)
            (make "ChaCha20-Poly1305 refuse"
                  (make-probe +open+ key *nonce* *extra* sealed (make-octets 16))
                  (append parts (list (cons "right tag" tag))))))))

(defun list-speeds ()
  (list (measure-per-octet "ChaCha20-Poly1305 seal"
                           (lambda (size)
                             (make-probe +seal+
                                         (make-octets 32) (make-octets 12) #()
                                         (make-octets size))))))

(add-group (make-group "sealing"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers
                       :list-speeds #'list-speeds))
