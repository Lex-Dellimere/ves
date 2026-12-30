;;;; X25519, Ed25519 and the arithmetic below them.

(require :curve-arithmetic (merge-pathnames "curves/arithmetic.lisp" *load-truename*))
(require :curve-exchange (merge-pathnames "curves/exchange.lisp" *load-truename*))
(require :curve-signatures (merge-pathnames "curves/signatures.lisp" *load-truename*))
(require :curve-points (merge-pathnames "curves/points.lisp" *load-truename*))

(defpackage :curves-group
  (:use :cl :octets :questions :groups :curve-works :curve-arithmetic :curve-exchange
        :curve-signatures :curve-points)
  (:import-from :edwards-25519 #:*base* #:encode-point)
  (:import-from :seeded-random #:make-chance))

(in-package :curves-group)

(defun list-questions ()
  (let ((source (make-chance 25519)))
    (append (list-field-edges source)
            (list-scalar-edges)
            (list-published-exchanges)
            (list-drawn-exchanges source)
            (list-low-exchanges source)
            (list-wycheproof-exchanges)
            (list-published-signatures)
            (list-drawn-signatures source)
            (list-refused-signatures)
            (list-point-encodings source)
            (list-combined-scalars source)
            (list-table-points)
            (list-wycheproof-signatures))))

(defun list-secrets ()
  (append (list-arithmetic-secrets)
          (list-exchange-secrets)
          (list-signature-secrets)))

(defun list-leftovers (mark)
  (append (list-exchange-leftovers (funcall mark 32 1))
          (list-signature-leftovers (funcall mark 32 2) (funcall mark 32 3))))

(defun measure-run (name work &rest fields)
  "One run against a decoding, so the start of the program does not count."
  (make-measure name
                (list (make-probe +decode+ (make-octets 32)) (apply #'make-probe work fields))
                1
                "a run"))

(defun list-speeds ()
  (let ((message (encode-text "message")))
    (list (measure-run "X25519 public key" +find-exchange-key+ (write-little 7 32))
          (measure-run "Ed25519 sign" +sign-without-random+ (make-octets 32) message)
          (measure-run "Ed25519 verify" +verify+ (encode-point *base*) message (make-octets 64)))))

(add-group (make-group "curves"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers
                       :list-speeds #'list-speeds))
