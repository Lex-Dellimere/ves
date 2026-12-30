;;;; Keys, signatures and shared secrets of Ed25519 and X25519 from OpenSSL.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :libcrypto (merge-pathnames "libcrypto.lisp" *load-truename*))

(defpackage :openssl-curve-25519
  (:use :cl :sb-alien :octets :libcrypto)
  (:export #:find-ed-25519-key #:sign-ed-25519 #:find-x-25519-key #:agree-x-25519))

(in-package :openssl-curve-25519)

(defconstant +key-size+ 32)
(defconstant +signature-size+ 64)

(define-alien-routine ("EVP_PKEY_new_raw_private_key_ex" make-private-key) system-area-pointer
  (library system-area-pointer)
  (kind c-string)
  (properties system-area-pointer)
  (octets system-area-pointer)
  (size size-t))

(define-alien-routine ("EVP_PKEY_new_raw_public_key_ex" make-public-key) system-area-pointer
  (library system-area-pointer)
  (kind c-string)
  (properties system-area-pointer)
  (octets system-area-pointer)
  (size size-t))

(define-alien-routine ("EVP_PKEY_free" free-key) void
  (key system-area-pointer))

(define-alien-routine ("EVP_PKEY_get_raw_public_key" read-public-key) int
  (key system-area-pointer)
  (octets system-area-pointer)
  (size (* size-t)))

(define-alien-routine ("EVP_MD_CTX_new" make-state) system-area-pointer)

(define-alien-routine ("EVP_MD_CTX_free" free-state) void
  (state system-area-pointer))

(define-alien-routine ("EVP_DigestSignInit" start-signature) int
  (state system-area-pointer)
  (key-state system-area-pointer)
  (kind system-area-pointer)
  (engine system-area-pointer)
  (key system-area-pointer))

(define-alien-routine ("EVP_DigestSign" sign-at-once) int
  (state system-area-pointer)
  (signature system-area-pointer)
  (signature-size (* size-t))
  (message system-area-pointer)
  (message-size size-t))

(define-alien-routine ("EVP_PKEY_CTX_new_from_pkey" make-exchange) system-area-pointer
  (library system-area-pointer)
  (key system-area-pointer)
  (properties system-area-pointer))

(define-alien-routine ("EVP_PKEY_CTX_free" free-exchange) void
  (exchange system-area-pointer))

(define-alien-routine ("EVP_PKEY_derive_init" start-exchange) int
  (exchange system-area-pointer))

(define-alien-routine ("EVP_PKEY_derive_set_peer" set-peer) int
  (exchange system-area-pointer)
  (peer system-area-pointer))

(define-alien-routine ("EVP_PKEY_derive" finish-exchange) int
  (exchange system-area-pointer)
  (shared system-area-pointer)
  (size (* size-t)))

(defun call-with-private-key (kind octets function)
  (with-pointers ((start octets))
    (with-released (key (make-private-key (null-pointer) kind (null-pointer)
                                          start (length octets))
                        free-key)
      (funcall function key))))

(defun find-public-key (kind octets)
  (let ((public (make-octets +key-size+)))
    (call-with-private-key
     kind octets
     (lambda (key)
       (with-alien ((size size-t +key-size+))
         (with-pointers ((start public))
           (check-answer (read-public-key key start (addr size)) "EVP_PKEY_get_raw_public_key")))))

    public))

(defun find-ed-25519-key (seed)
  "The public key of a seed of 32 bytes."
  (find-public-key "ED25519" seed))

(defun find-x-25519-key (private)
  "The public key of a private key of 32 bytes."
  (find-public-key "X25519" private))

(defun sign-ed-25519 (seed message)
  (let ((signature (make-octets +signature-size+)))
    (call-with-private-key
     "ED25519" seed
     (lambda (key)
       (with-released (state (make-state) free-state)
         (check-answer (start-signature state (null-pointer) (null-pointer) (null-pointer) key)
                       "EVP_DigestSignInit")
         (with-alien ((size size-t +signature-size+))
           (with-pointers ((start signature) (message-start message))
             (check-answer (sign-at-once state start (addr size) message-start (length message))
                           "EVP_DigestSign"))))))

    signature))

(defun read-shared-secret (exchange peer)
  (let ((shared (make-octets +key-size+)))
    (check-answer (start-exchange exchange) "EVP_PKEY_derive_init")
    (check-answer (set-peer exchange peer) "EVP_PKEY_derive_set_peer")

    (with-alien ((size size-t +key-size+))
      (with-pointers ((start shared))
        (check-answer (finish-exchange exchange start (addr size)) "EVP_PKEY_derive")))

    shared))

(defun agree-x-25519 (private public)
  "The shared secret. OpenSSL refuses one of zeros."
  (call-with-private-key
   "X25519" private
   (lambda (key)
     (with-pointers ((public-start public))
       (with-released (peer (make-public-key (null-pointer) "X25519" (null-pointer)
                                             public-start (length public))
                            free-key)
         (with-released (exchange (make-exchange (null-pointer) key (null-pointer)) free-exchange)
           (read-shared-secret exchange peer)))))))

(provide :openssl-curve-25519)
