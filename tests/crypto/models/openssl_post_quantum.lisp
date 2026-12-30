;;;; ML-KEM, ML-DSA and SLH-DSA from OpenSSL 3.5. An algorithm is a name such as ML-KEM-768.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :libcrypto (merge-pathnames "libcrypto.lisp" *load-truename*))

(defpackage :openssl-post-quantum
  (:use :cl :sb-alien :octets :libcrypto)
  (:export #:encapsulate-secret #:decapsulate-secret #:sign-message #:find-public-key))

(in-package :openssl-post-quantum)

(defconstant +shared-size+ 32)

(define-alien-routine ("EVP_PKEY_CTX_new_from_name" make-work-by-name) system-area-pointer
  (library system-area-pointer)
  (algorithm c-string)
  (properties system-area-pointer))

(define-alien-routine ("EVP_PKEY_CTX_new_from_pkey" make-work-with-key) system-area-pointer
  (library system-area-pointer)
  (key system-area-pointer)
  (properties system-area-pointer))

(define-alien-routine ("EVP_PKEY_CTX_free" free-work) void
  (work system-area-pointer))

(define-alien-routine ("EVP_PKEY_CTX_ctrl_str" set-option) int
  (work system-area-pointer)
  (name c-string)
  (value c-string))

(define-alien-routine ("EVP_PKEY_keygen_init" start-key) int
  (work system-area-pointer))

(define-alien-routine ("EVP_PKEY_keygen" make-key) int
  (work system-area-pointer)
  (place (* system-area-pointer)))

(define-alien-routine ("EVP_PKEY_free" free-key) void
  (key system-area-pointer))

(define-alien-routine ("EVP_PKEY_get_raw_public_key" read-public-key) int
  (key system-area-pointer)
  (octets system-area-pointer)
  (size (* size-t)))

(define-alien-routine ("EVP_PKEY_encapsulate_init" start-encapsulation) int
  (work system-area-pointer)
  (parameters system-area-pointer))

(define-alien-routine ("EVP_PKEY_encapsulate" encapsulate) int
  (work system-area-pointer)
  (sealed system-area-pointer)
  (sealed-size (* size-t))
  (shared system-area-pointer)
  (shared-size (* size-t)))

(define-alien-routine ("EVP_PKEY_decapsulate_init" start-decapsulation) int
  (work system-area-pointer)
  (parameters system-area-pointer))

(define-alien-routine ("EVP_PKEY_decapsulate" decapsulate) int
  (work system-area-pointer)
  (shared system-area-pointer)
  (shared-size (* size-t))
  (sealed system-area-pointer)
  (sealed-size size-t))

(define-alien-routine ("EVP_MD_CTX_new" make-state) system-area-pointer)

(define-alien-routine ("EVP_MD_CTX_free" free-state) void
  (state system-area-pointer))

(define-alien-routine ("EVP_DigestSignInit_ex" start-signature) int
  (state system-area-pointer)
  (work-place (* system-area-pointer))
  (digest system-area-pointer)
  (library system-area-pointer)
  (properties system-area-pointer)
  (key system-area-pointer)
  (parameters system-area-pointer))

(define-alien-routine ("EVP_DigestSign" sign-at-once) int
  (state system-area-pointer)
  (signature system-area-pointer)
  (signature-size (* size-t))
  (message system-area-pointer)
  (message-size size-t))

(defun make-key-from-seed (work seed)
  (check-answer (start-key work) "EVP_PKEY_keygen_init")
  (check-answer (set-option work "hexseed" (print-hex seed)) "the seed")

  (with-alien ((key system-area-pointer (null-pointer)))
    (check-answer (make-key work (addr key)) "EVP_PKEY_keygen")
    key))

(defun call-with-key (algorithm seed function)
  (with-released (work (make-work-by-name (null-pointer) algorithm (null-pointer)) free-work)
    (with-released (key (make-key-from-seed work seed) free-key)
      (funcall function key))))

(defun read-key (key)
  (with-alien ((size size-t))
    (check-answer (read-public-key key (null-pointer) (addr size)) "EVP_PKEY_get_raw_public_key")

    (let ((octets (make-octets size)))
      (with-pointers ((start octets))
        (check-answer (read-public-key key start (addr size)) "EVP_PKEY_get_raw_public_key"))

      octets)))

(defun find-public-key (algorithm seed)
  (call-with-key algorithm seed #'read-key))

(defun run-encapsulation (work)
  (with-alien ((sealed-size size-t) (shared-size size-t))
    (check-answer (encapsulate work (null-pointer) (addr sealed-size)
                               (null-pointer) (addr shared-size))
                  "EVP_PKEY_encapsulate")

    (let ((sealed (make-octets sealed-size))
          (shared (make-octets shared-size)))
      (with-pointers ((sealed-start sealed) (shared-start shared))
        (check-answer (encapsulate work sealed-start (addr sealed-size)
                                   shared-start (addr shared-size))
                      "EVP_PKEY_encapsulate"))

      (values shared sealed))))

(defun encapsulate-secret (algorithm seed randomness)
  "The shared secret and the cipher text that 32 random bytes give under the key of a seed."
  (call-with-key
   algorithm seed
   (lambda (key)
     (with-released (work (make-work-with-key (null-pointer) key (null-pointer)) free-work)
       (check-answer (start-encapsulation work (null-pointer)) "EVP_PKEY_encapsulate_init")
       (check-answer (set-option work "hexikme" (print-hex randomness)) "the random bytes")
       (run-encapsulation work)))))

(defun run-decapsulation (work sealed)
  (let ((shared (make-octets +shared-size+)))
    (with-alien ((size size-t +shared-size+))
      (with-pointers ((shared-start shared) (sealed-start sealed))
        (check-answer (decapsulate work shared-start (addr size) sealed-start (length sealed))
                      "EVP_PKEY_decapsulate")))

    shared))

(defun decapsulate-secret (algorithm seed sealed)
  "The shared secret. A changed cipher text of the right size gives another one."
  (call-with-key
   algorithm seed
   (lambda (key)
     (with-released (work (make-work-with-key (null-pointer) key (null-pointer)) free-work)
       (check-answer (start-decapsulation work (null-pointer)) "EVP_PKEY_decapsulate_init")
       (run-decapsulation work sealed)))))

(defun start-with-context (state key context)
  "The state frees the work that it gives."
  (with-alien ((work system-area-pointer (null-pointer)))
    (check-answer (start-signature state (addr work) (null-pointer) (null-pointer)
                                   (null-pointer) key (null-pointer))
                  "EVP_DigestSignInit_ex")
    (check-answer (set-option work "deterministic" "1") "a signature without random bytes")

    (when (plusp (length context))
      (check-answer (set-option work "hexcontext-string" (print-hex context)) "the context"))))

(defun run-signature (state message)
  (with-alien ((size size-t))
    (with-pointers ((message-start message))
      (check-answer (sign-at-once state (null-pointer) (addr size) message-start (length message))
                    "EVP_DigestSign")

      (let ((signature (make-octets size)))
        (with-pointers ((start signature))
          (check-answer (sign-at-once state start (addr size) message-start (length message))
                        "EVP_DigestSign"))

        (subseq signature 0 size)))))

(defun sign-message (algorithm seed message &optional (context (make-octets 0)))
  "The public key, and a signature that is the same at every call."
  (call-with-key
   algorithm seed
   (lambda (key)
     (with-released (state (make-state) free-state)
       (start-with-context state key context)

       (values (read-key key)
               (run-signature state message))))))

(provide :openssl-post-quantum)
