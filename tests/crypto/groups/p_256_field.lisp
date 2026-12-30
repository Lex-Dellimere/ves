;;;; The arithmetic of Crypto::P256Field at the edges of its words, against Lisp's whole numbers.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :modular (merge-pathnames "../models/modular.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../models/p_256.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))

(defpackage :p-256-field-group
  (:use :cl :octets :questions :groups :modular :p-256 :seeded-random))

(in-package :p-256-field-group)

(defconstant +multiply+ 1)
(defconstant +add+ 2)
(defconstant +subtract+ 3)
(defconstant +enter+ 4)
(defconstant +leave+ 5)
(defconstant +invert+ 6)

(defconstant +limit+ (expt 2 256)
  "A number in the form of the field is multiplied by this.")

(defparameter *back* (invert-modulo +limit+ *prime*))

(defparameter *words*
  (list 0 1 (1- (expt 2 31)) (expt 2 31) (- (expt 2 32) 2) (1- (expt 2 32))))

(defun pack-reduced (number)
  (pack-numbers (mod number *prime*)))

(defun draw-number-of-edges (source)
  (loop for place below 8
        sum (ash (choose source *words*) (* 32 place))))

(defun list-edges (source)
  "Numbers below 2^256, some of them not below the prime."
  (append (list 0 1 2 (- *prime* 2) (- *prime* 1) *prime* (+ *prime* 1) (- +limit+ *prime*)
                (- +limit+ 2) (- +limit+ 1) (1- (expt 2 96)) (expt 2 96) (expt 2 192)
                (1- (expt 2 224)) (expt 2 224) (expt 2 255))
          (loop repeat 40
                collect (draw-number-of-edges source))))

(defun ask-for-product (one two)
  (make-question (format nil "~(~X times ~X~)" one two)
                 +multiply+
                 (list (pack-numbers one) (pack-reduced two))
                 (pack-reduced (* one two *back*))))

(defun list-products (source numbers below)
  (append (loop for one in numbers
                append (loop for two in below
                             collect (ask-for-product one two)))
          (loop repeat 1000
                for one = (draw-below source +limit+)
                for two = (draw-below source *prime*)
                collect (ask-for-product one two))))

(defun list-sums (below)
  (loop for one in below
        append (loop for two in below
                     for fields = (list (pack-numbers one) (pack-numbers two))
                     collect (make-question (format nil "~(~X and ~X~)" one two)
                                            +add+ fields (pack-reduced (+ one two)))
                     collect (make-question (format nil "~(~X less ~X~)" one two)
                                            +subtract+ fields (pack-reduced (- one two))))))

(defun list-forms (numbers)
  (loop for number in numbers
        for fields = (list (pack-numbers number))
        collect (make-question (format nil "~(~X~) enters" number)
                               +enter+ fields (pack-reduced (* number +limit+)))
        collect (make-question (format nil "~(~X~) leaves" number)
                               +leave+ fields (pack-reduced (* number *back*)))))

(defun list-large (source)
  "A public key enters before its range is checked, so numbers from the prime up count too."
  (loop repeat 200
        collect (draw-range source *prime* +limit+)))

(defun find-inverse (number)
  "The inverse of a number in the form of the field. That of 0 is 0."
  (if (zerop number)
      0
      (* (invert-modulo (* number *back*) *prime*) +limit+)))

(defun list-inverses (numbers)
  (loop for number in numbers
        collect (make-question (format nil "~(~X~) inverted" number)
                               +invert+
                               (list (pack-numbers number))
                               (pack-reduced (find-inverse number)))))

(defun list-questions ()
  (let* ((source (make-chance "P-256 field"))
         (numbers (list-edges source))
         (below (remove-if-not (lambda (number) (< number *prime*)) numbers)))
    (append (list-products source numbers below)
            (list-sums below)
            (list-forms (append numbers (list-large source)))
            (list-inverses (subseq below 0 20)))))

(add-group (make-group "p_256_field" :list-questions #'list-questions))
