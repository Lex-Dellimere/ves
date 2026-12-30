;;;; Signatures of Ed25519 as Crypto::Ed25519 makes and checks them.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :edwards-25519 (merge-pathnames "edwards_25519.lisp" *load-truename*))
(require :x-25519 (merge-pathnames "x_25519.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "openssl_digests.lisp" *load-truename*))

(defpackage :ed-25519
  (:use :cl :octets :edwards-25519)
  (:import-from :x-25519 #:clamp-scalar)
  (:export #:hash-parts #:find-secret-scalar #:find-prefix #:make-challenge #:sign-message
           #:is-equation-right #:is-signature-right))

(in-package :ed-25519)

(defun hash-parts (&rest parts)
  (openssl-digests:compute-digest "SHA512" (join-list parts)))

(defun find-secret-scalar (seed)
  (clamp-scalar (subseq (hash-parts seed) 0 32)))

(defun find-prefix (seed &optional extra)
  "The bytes that go before a message in the hash for its nonce. Extra bytes are mixed in first."
  (let ((prefix (subseq (hash-parts seed) 32)))
    (if extra
        (subseq (hash-parts prefix extra) 0 32)
        prefix)))

(defun make-challenge (commitment public message)
  (mod (read-little (hash-parts commitment public message)) *order*))

(defun sign-message (seed message &optional extra)
  "The public key and the signature."
  (let* ((scalar (find-secret-scalar seed))
         (nonce (mod (read-little (hash-parts (find-prefix seed extra) message)) *order*))
         (public (encode-point (multiply-point scalar *base*)))
         (commitment (encode-point (multiply-point nonce *base*)))
         (challenge (make-challenge commitment public message)))
    (values public
            (join-octets commitment
                         (write-little (mod (+ nonce (* challenge scalar)) *order*) 32)))))

(defun is-equation-right (key public message signature)
  "Whether the sum of both products gives the commitment, for a key that is a point."
  (let* ((commitment (subseq signature 0 32))
         (scalar (read-little (subseq signature 32)))
         (challenge (make-challenge commitment public message))
         (sum (add-points (multiply-point scalar *base*)
                          (multiply-point challenge (negate-point key)))))
    (equalp (encode-point sum) commitment)))

(defun is-low-commitment (commitment)
  "Whether it encodes the neutral point or the one of order 2."
  (member (read-little commitment) (list 1 (1- *prime*))))

(defun is-signature-right (public message signature)
  "The rules in the documentation of Crypto::Ed25519."
  (let ((key (decode-point public)))
    (and key
         (= (length signature) 64)
         (notany (lambda (small) (is-same-point key small)) *small-points*)
         (< (read-little (subseq signature 32)) *order*)
         (not (is-low-commitment (subseq signature 0 32)))
         (is-equation-right key public message signature))))

(provide :ed-25519)
