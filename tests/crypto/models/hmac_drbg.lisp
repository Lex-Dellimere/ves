;;;; HMAC_DRBG over SHA-256, section 10.1.2 of SP 800-90A Rev. 1.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "openssl_codes.lisp" *load-truename*))

(defpackage :hmac-drbg
  (:use :cl :octets)
  (:export #:make-generator #:generator-key #:generator-value #:mix-seed #:generate-octets))

(in-package :hmac-drbg)

(defstruct (generator (:constructor make-raw-generator))
  (key (make-octets 32))
  (value (make-octets 32 1)))

(defun compute-code (generator &rest parts)
  (openssl-codes:compute-hmac "SHA256" (generator-key generator) (join-list parts)))

(defun mix-round (generator number seed)
  (let ((value (generator-value generator)))
    (setf (generator-key generator) (compute-code generator value (vector number) seed))
    (setf (generator-value generator) (compute-code generator value))))

(defun mix-seed (generator seed)
  "An empty seed gets one round and any other two."
  (mix-round generator 0 seed)

  (when (plusp (length seed))
    (mix-round generator 1 seed)))

(defun make-generator (seed)
  (let ((generator (make-raw-generator)))
    (mix-seed generator seed)

    generator))

(defun generate-octets (generator size)
  (let ((blocks (loop repeat (ceiling size 32)
                      do (setf (generator-value generator)
                               (compute-code generator (generator-value generator)))
                      collect (generator-value generator))))
    (mix-seed generator (make-octets 0))

    (subseq (join-list blocks) 0 size)))

(provide :hmac-drbg)
