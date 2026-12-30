;;;; Signatures of ECDSA over P-256 from OpenSSL, in the form of DER.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :libcrypto (merge-pathnames "libcrypto.lisp" *load-truename*))

(defpackage :openssl-ecdsa
  (:use :cl :sb-alien :octets :libcrypto)
  (:export #:sign-digest-anew #:is-ecdsa-right #:encode-signature))

(in-package :openssl-ecdsa)

(defconstant +curve-number+ 415)
(defconstant +number-size+ 32)
(defconstant +most-octets+ 72)

(define-alien-routine ("EC_KEY_new_by_curve_name" make-key) system-area-pointer
  (number int))

(define-alien-routine ("EC_KEY_free" free-key) void
  (key system-area-pointer))

(define-alien-routine ("EC_KEY_oct2key" set-public-key) int
  (key system-area-pointer)
  (octets system-area-pointer)
  (size size-t)
  (numbers system-area-pointer))

(define-alien-routine ("EC_KEY_oct2priv" set-private-key) int
  (key system-area-pointer)
  (octets system-area-pointer)
  (size size-t))

(define-alien-routine ("ECDSA_verify" check-signature) int
  (kind int)
  (digest system-area-pointer)
  (digest-size int)
  (signature system-area-pointer)
  (signature-size int)
  (key system-area-pointer))

(define-alien-routine ("ECDSA_sign" make-signature) int
  (kind int)
  (digest system-area-pointer)
  (digest-size int)
  (signature system-area-pointer)
  (signature-size (* unsigned-int))
  (key system-area-pointer))

(define-alien-routine ("BN_bin2bn" make-number) system-area-pointer
  (octets system-area-pointer)
  (size int)
  (number system-area-pointer))

(define-alien-routine ("ECDSA_SIG_new" make-pair) system-area-pointer)

(define-alien-routine ("ECDSA_SIG_free" free-pair) void
  (pair system-area-pointer))

(define-alien-routine ("ECDSA_SIG_set0" give-numbers) int
  (pair system-area-pointer)
  (commitment system-area-pointer)
  (response system-area-pointer))

(define-alien-routine ("i2d_ECDSA_SIG" write-pair) int
  (pair system-area-pointer)
  (place (* system-area-pointer)))

(defun is-ecdsa-right (public digest signature)
  "public has 65 bytes, a 4 and both coordinates."
  (with-released (key (make-key +curve-number+) free-key)
    (with-pointers ((public-start public) (digest-start digest) (signature-start signature))
      (check-answer (set-public-key key public-start (length public) (null-pointer))
                    "EC_KEY_oct2key")
      (= 1 (check-signature 0 digest-start (length digest)
                            signature-start (length signature) key)))))

(defun sign-digest-anew (scalar digest)
  "Each call draws a new secret number, so no two signatures are the same."
  (let ((signature (make-octets +most-octets+)))
    (with-released (key (make-key +curve-number+) free-key)
      (with-alien ((size unsigned-int))
        (with-pointers ((scalar-start (write-big scalar +number-size+))
                        (digest-start digest)
                        (signature-start signature))
          (check-answer (set-private-key key scalar-start +number-size+) "EC_KEY_oct2priv")
          (check-answer (make-signature 0 digest-start (length digest)
                                        signature-start (addr size) key)
                        "ECDSA_sign"))

        (subseq signature 0 size)))))

(defun read-number (number)
  (with-pointers ((start (write-big number +number-size+)))
    (check-pointer (make-number start +number-size+ (null-pointer)) "BN_bin2bn")))

(defun encode-signature (commitment response)
  (let ((encoded (make-octets +most-octets+)))
    (with-released (pair (make-pair) free-pair)
      ;; The pair owns both numbers from here on and frees them.
      (check-answer (give-numbers pair (read-number commitment) (read-number response))
                    "ECDSA_SIG_set0")

      (with-pointers ((start encoded))
        (with-alien ((place system-area-pointer start))
          (subseq encoded 0 (write-pair pair (addr place))))))))

(provide :openssl-ecdsa)
