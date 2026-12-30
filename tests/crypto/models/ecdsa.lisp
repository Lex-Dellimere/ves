;;;; Signatures of ECDSA over P-256 with the secret number of RFC 6979.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :modular (merge-pathnames "modular.lisp" *load-truename*))
(require :p-256 (merge-pathnames "p_256.lisp" *load-truename*))
(require :hmac-drbg (merge-pathnames "hmac_drbg.lisp" *load-truename*))
(require :openssl-p-256 (merge-pathnames "openssl_p_256.lisp" *load-truename*))

(defpackage :ecdsa
  (:use :cl :octets :modular :hmac-drbg)
  (:import-from :p-256 #:*order* #:pack-numbers)
  (:export #:seed-generator #:sign-digest))

(in-package :ecdsa)

(defun seed-generator (scalar digest extra)
  "Extra bytes stand where section 3.6 of RFC 6979 has them."
  (make-generator (join-octets (pack-numbers scalar (mod (read-big digest) *order*)) extra)))

(defun find-commitment (drawn)
  "The first coordinate of a multiple of the base point, modulo the order."
  (mod (read-big (subseq (openssl-p-256:find-p-256-key drawn) 1 33)) *order*))

(defun find-response (scalar message drawn commitment)
  (mod (* (invert-modulo drawn *order*) (+ message (* commitment scalar))) *order*))

(defun sign-digest (scalar digest &key (extra (make-octets 0)) (skipped 0))
  "64 bytes. skipped says how many numbers of the generator go unused."
  (let ((generator (seed-generator scalar digest extra))
        (message (read-big digest)))
    (loop repeat skipped
          do (generate-octets generator 32))

    (loop for drawn = (read-big (generate-octets generator 32))
          for commitment = (if (< 0 drawn *order*) (find-commitment drawn) 0)
          for response = (if (plusp commitment)
                             (find-response scalar message drawn commitment)
                             0)
          when (plusp response)
            return (pack-numbers commitment response))))

(provide :ecdsa)
