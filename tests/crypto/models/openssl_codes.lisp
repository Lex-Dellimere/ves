;;;; Message codes from OpenSSL, and HKDF over its HMAC.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :libcrypto (merge-pathnames "libcrypto.lisp" *load-truename*))

(defpackage :openssl-codes
  (:use :cl :sb-alien :octets :libcrypto)
  (:export #:compute-hmac #:compute-cmac #:extract-root #:expand-root #:derive-key))

(in-package :openssl-codes)

(defconstant +most-octets+ 64)

(define-alien-routine ("EVP_Q_mac" compute-at-once) system-area-pointer
  (library system-area-pointer)
  (name c-string)
  (properties system-area-pointer)
  (part-name c-string)
  (parameters system-area-pointer)
  (key system-area-pointer)
  (key-size size-t)
  (data system-area-pointer)
  (data-size size-t)
  (code system-area-pointer)
  (room size-t)
  (code-size (* size-t)))

(defun compute-code (name part-name key data)
  (let ((code (make-octets +most-octets+)))
    (with-alien ((size size-t))
      (with-pointers ((key-start key) (data-start data) (code-start code))
        (check-pointer (compute-at-once (null-pointer) name (null-pointer) part-name (null-pointer)
                                        key-start (length key) data-start (length data)
                                        code-start +most-octets+ (addr size))
                       name))

      (subseq code 0 size))))

(defun compute-hmac (digest key data)
  "digest is the name of a hash, such as SHA256."
  (compute-code "HMAC" digest key data))

(defun compute-cmac (key data)
  (compute-code "CMAC" (format nil "AES-~D-CBC" (* 8 (length key))) key data))

(defun extract-root (digest source salt)
  (compute-hmac digest salt source))

(defun expand-root (digest root label size)
  "The second half of HKDF, RFC 5869 section 2.3."
  (loop with made = (make-octets 0)
        for number from 1
        for block = (make-octets 0)
          then (compute-hmac digest root (join-octets block label (vector (1- number))))
        do (setf made (join-octets made block))
        until (>= (length made) size)
        finally (return (subseq made 0 size))))

(defun derive-key (digest source salt label size)
  (expand-root digest (extract-root digest source salt) label size))

(provide :openssl-codes)
