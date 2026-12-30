;;;; What ECDSA and ECDH over P-256 must not leave in memory.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :modular (merge-pathnames "../../models/modular.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../../models/p_256.lisp" *load-truename*))
(require :p-256-comb (merge-pathnames "../../models/p_256_comb.lisp" *load-truename*))
(require :hmac-drbg (merge-pathnames "../../models/hmac_drbg.lisp" *load-truename*))
(require :ecdsa (merge-pathnames "../../models/ecdsa.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../../models/openssl_digests.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../../models/openssl_codes.lisp" *load-truename*))
(require :prime-curve-works (merge-pathnames "works.lisp" *load-truename*))
(require :prime-curve-agreements (merge-pathnames "agreements.lisp" *load-truename*))

(defpackage :prime-curve-leftovers
  (:use :cl :octets :questions :groups :modular :p-256 :p-256-comb :hmac-drbg :ecdsa
        :prime-curve-works :prime-curve-agreements)
  (:export #:list-curve-leftovers))

(in-package :prime-curve-leftovers)

(defparameter *digest* (openssl-digests:compute-digest "SHA256" (encode-text "digest")))

(defun list-forms (name number modulus)
  "A number as the library keeps it: bytes, words, and words in the form of Montgomery."
  (list (cons (format nil "~A bytes" name) (write-big number 32))
        (cons (format nil "~A words" name) (write-little number 32))
        (cons (format nil "~A kept" name)
              (write-little (mod (* number (expt 2 256)) modulus) 32))))

(defun list-point-forms (point)
  (destructuring-bind (x-coordinate y-coordinate z-coordinate) point
    (append (list-forms "point x" x-coordinate *prime*)
            (list-forms "point y" y-coordinate *prime*)
            (list-forms "point z" z-coordinate *prime*)
            (list-forms "point inverse of z" (invert-modulo z-coordinate *prime*) *prime*))))

(defun find-x-coordinate (point)
  "The first coordinate after the division."
  (mod (* (first point) (invert-modulo (third point) *prime*)) *prime*))

(defun list-state-parts (generator name)
  (list (cons (format nil "~A key" name) (generator-key generator))
        (cons (format nil "~A value" name) (generator-value generator))))

(defun list-equation-parts (scalar drawn commitment)
  "The numbers that solve the equation of a signature."
  (let ((product (* commitment scalar)))
    (append (list-forms "scalar" scalar *order*)
            (list-forms "number" drawn *order*)
            (list-forms "inverse of number" (invert-modulo drawn *order*) *order*)
            (list-forms "r times scalar" (mod product *order*) *order*)
            (list-forms "sum" (mod (+ (read-big *digest*) product) *order*) *order*))))

(defun list-signing-parts (key extra)
  (let* ((scalar (read-big key))
         (generator (seed-generator scalar *digest* extra))
         (seeded (list-state-parts generator "seeded"))
         (drawn (read-big (generate-octets generator 32)))
         (point (find-last-point-of-base drawn))
         (commitment (mod (find-x-coordinate point) *order*)))
    (append seeded
            (list-state-parts generator "last")
            (list-equation-parts scalar drawn commitment)
            (list-point-forms point))))

(defun list-agreement-parts (key peer)
  (let* ((point (find-last-point (read-big key) peer))
         (shared (find-x-coordinate point)))
    (append (list-forms "scalar" (read-big key) *order*)
            (list-forms "shared" shared *prime*)
            (list-point-forms point)
            (list (cons "root"
                        (openssl-codes:extract-root "SHA256" (pack-numbers shared) *salt*))))))

(defun list-signing-leftovers (key extra)
  (list (make-leftover "ECDSA sign"
                       (make-probe +sign+ key *digest* extra)
                       (append (list-signing-parts key extra)
                               (list (cons "random bytes" extra))))
        (make-leftover "ECDSA sign_without_random"
                       (make-probe +sign+ key *digest*)
                       (list-signing-parts key (make-octets 0)))))

(defun list-agreement-leftovers (key)
  (let* ((peer (multiply-point 12345 *base*))
         (peer-key (pack-key (point-x-coordinate peer) (point-y-coordinate peer))))
    (list (make-leftover "ECDH agree and extract"
                         (make-probe +agree+ key peer-key *salt* *label*)
                         (list-agreement-parts key peer)))))

(defun list-key-leftovers (key)
  (let* ((scalar (read-big key))
         (scalar-parts (list-forms "scalar" scalar *order*))
         (parts (append scalar-parts (list-point-forms (find-last-point-of-base scalar)))))
    (list (make-leftover "ECDH derive_public_key" (make-probe +find-key+ key) parts)
          (make-leftover "ECDH make_key" (make-probe +make-agreement-key+ key) scalar-parts)
          (make-leftover "ECDSA make_key" (make-probe +make-signing-key+ key) parts))))

(defun list-curve-leftovers (key extra)
  (append (list-signing-leftovers key extra)
          (list-agreement-leftovers key)
          (list-key-leftovers key)))

(provide :prime-curve-leftovers)
