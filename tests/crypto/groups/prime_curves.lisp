;;;; HMAC_DRBG, the arithmetic of prime fields, and ECDH and ECDSA over P-256.

(require :prime-curve-generators
         (merge-pathnames "prime_curves/generators.lisp" *load-truename*))
(require :prime-curve-arithmetic
         (merge-pathnames "prime_curves/arithmetic.lisp" *load-truename*))
(require :prime-curve-keys (merge-pathnames "prime_curves/keys.lisp" *load-truename*))
(require :prime-curve-agreements
         (merge-pathnames "prime_curves/agreements.lisp" *load-truename*))
(require :prime-curve-signatures
         (merge-pathnames "prime_curves/signatures.lisp" *load-truename*))
(require :prime-curve-leftovers
         (merge-pathnames "prime_curves/leftovers.lisp" *load-truename*))

(defpackage :prime-curves-group
  (:use :cl :octets :questions :groups :prime-curve-works :prime-curve-generators
        :prime-curve-arithmetic :prime-curve-keys :prime-curve-agreements
        :prime-curve-signatures :prime-curve-leftovers))

(in-package :prime-curves-group)

(defun list-questions ()
  (append (list-generators)
          (list-arithmetic)
          (list-keys)
          (list-table-points)
          (list-agreements)
          (list-signatures)
          (list-made-signatures)
          (list-forged-signatures)
          (list-against-openssl)
          (list-encodings)))

(defun list-scalar-secrets ()
  "The runs with a secret scalar, which take too long for every filling."
  (list (make-secret "ECDH derive_public_key"
                     (lambda (filling)
                       (make-probe +find-key+ (make-scalar-filling filling)))
                     :fillings 3)
        (make-secret "ECDH agree and extract"
                     (lambda (filling)
                       (make-probe +agree+
                                   (make-scalar-filling filling) *base-key* *salt* *label*))
                     :fillings 3)
        (make-secret "ECDSA sign"
                     (lambda (filling)
                       (make-probe +sign+
                                   (make-scalar-filling filling)
                                   (make-range 32)
                                   (make-octets 32)))
                     :fillings 2)))

(defun list-secrets ()
  (append (list-generator-secrets)
          (list-arithmetic-secrets)
          (list-scalar-secrets)))

(defun list-leftovers (mark)
  (append (list-generator-leftovers (funcall mark 48 5) (funcall mark 32 6))
          (list-curve-leftovers (funcall mark 32 7) (funcall mark 32 8))))

(add-group (make-group "prime_curves"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers))
