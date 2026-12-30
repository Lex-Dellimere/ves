;;;; Hashes from OpenSSL. A name is that of OpenSSL, such as SHA256, SHA3-512 or SHAKE128.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :libcrypto (merge-pathnames "libcrypto.lisp" *load-truename*))

(defpackage :openssl-digests
  (:use :cl :sb-alien :octets :libcrypto)
  (:export #:compute-digest #:compute-stream))

(in-package :openssl-digests)

(defconstant +most-octets+ 64)

(define-alien-routine ("EVP_get_digestbyname" find-digest) system-area-pointer
  (name c-string))

(define-alien-routine ("EVP_Digest" digest-at-once) int
  (data system-area-pointer)
  (size size-t)
  (digest system-area-pointer)
  (digest-size (* unsigned-int))
  (kind system-area-pointer)
  (engine system-area-pointer))

(define-alien-routine ("EVP_MD_CTX_new" make-state) system-area-pointer)

(define-alien-routine ("EVP_MD_CTX_free" free-state) void
  (state system-area-pointer))

(define-alien-routine ("EVP_DigestInit_ex" start-digest) int
  (state system-area-pointer)
  (kind system-area-pointer)
  (engine system-area-pointer))

(define-alien-routine ("EVP_DigestUpdate" add-to-digest) int
  (state system-area-pointer)
  (data system-area-pointer)
  (size size-t))

(define-alien-routine ("EVP_DigestFinalXOF" finish-stream) int
  (state system-area-pointer)
  (stream system-area-pointer)
  (size size-t))

(defun find-kind (name)
  (check-pointer (find-digest name) name))

(defun compute-digest (name data)
  (let ((digest (make-octets +most-octets+)))
    (with-alien ((size unsigned-int))
      (with-pointers ((data-start data) (digest-start digest))
        (check-answer (digest-at-once data-start (length data) digest-start (addr size)
                                      (find-kind name) (null-pointer))
                      name))

      (subseq digest 0 size))))

(defun compute-stream (name data size)
  "The first bytes that SHAKE128 or SHAKE256 gives for data."
  (let ((stream (make-octets size)))
    (with-released (state (make-state) free-state)
      (with-pointers ((data-start data) (stream-start stream))
        (check-answer (start-digest state (find-kind name) (null-pointer)) name)
        (check-answer (add-to-digest state data-start (length data)) name)
        (check-answer (finish-stream state stream-start size) name)))

    stream))

(provide :openssl-digests)
