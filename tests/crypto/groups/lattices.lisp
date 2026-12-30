;;;; ML-KEM and ML-DSA.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :lattice-keys (merge-pathnames "lattices/keys.lisp" *load-truename*))
(require :lattice-signatures (merge-pathnames "lattices/signatures.lisp" *load-truename*))
(require :lattice-leftovers (merge-pathnames "lattices/leftovers.lisp" *load-truename*))

(defpackage :lattices-group
  (:use :cl :groups :lattice-keys :lattice-signatures :lattice-leftovers))

(in-package :lattices-group)

(defun list-questions ()
  (append (list-kem-questions)
          (list-signature-questions)))

(add-group (make-group "lattices"
                       :list-questions #'list-questions
                       :list-secrets #'list-kem-secrets
                       :list-leftovers #'list-kem-leftovers))
