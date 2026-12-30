;;;; Numbers modulo the prime and the order of Curve25519 at the edges of their words.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :modular (merge-pathnames "../../models/modular.lisp" *load-truename*))
(require :edwards-25519 (merge-pathnames "../../models/edwards_25519.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :curve-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :curve-arithmetic
  (:use :cl :octets :questions :groups :modular :seeded-random :curve-works)
  (:import-from :edwards-25519 #:*prime* #:*order*)
  (:export #:list-field-edges #:list-scalar-edges #:list-arithmetic-secrets))

(in-package :curve-arithmetic)

(defconstant +largest+ (1- (expt 2 256)))

(defun repeat-words (&rest words)
  "A number of 256 bits from a few words of 32 bits, the lowest one first."
  (loop for place below 8
        sum (ash (elt words (mod place (length words))) (* 32 place))))

(defparameter *field-edges*
  (append (list 0 1 2 18 19 20 38 (- *prime* 1) *prime* (+ *prime* 1) (+ *prime* 18)
                (- (* 2 *prime*) 1) (* 2 *prime*) (+ (* 2 *prime*) 1) (+ (* 2 *prime*) 37)
                (1- (expt 2 255)) (expt 2 255) (1- +largest+)
                (repeat-words #xFFFFFFFE) (repeat-words #xFFFFFFFF 0) (repeat-words 0 #xFFFFFFFF))
          (loop for place below 8
                collect (ash #xFFFFFFFF (* 32 place)))))

(defun compute-field-work (work one two)
  (ecase work
    (0 (* one two))
    (1 (+ one two))
    (2 (+ one (* two #x1FFFF)))
    (3 (- one two))))

(defun pack-number (number)
  (write-little number 32))

(defun pack-reduced (number)
  (pack-number (mod number *prime*)))

(defun list-field-pairs (source)
  (append (loop for one in *field-edges*
                append (loop for two in *field-edges*
                             collect (list one two)))
          (loop repeat 200
                for one = (draw-bits source 256)
                collect (list one (draw-bits source 256)))))

(defun list-field-powers ()
  (loop for one in *field-edges*
        append (loop for (work power) in `((4 ,(- *prime* 2)) (5 ,(- (expt 2 252) 3)) (6 1))
                     collect (make-question (format nil "field power ~D ~(~X~)" work one)
                                            +field+
                                            (list (pack-number one) #() (vector work))
                                            (pack-number (raise-modulo one power *prime*))))))

(defun list-field-edges (source)
  (let ((pairs (list-field-pairs source)))
    (append (loop for work below 4
                  append (loop for (one two) in pairs
                               for made = (compute-field-work work one two)
                               collect (make-question
                                        (format nil "field ~D ~(~X ~X~)" work one two)
                                        +field+
                                        (list (pack-number one) (pack-number two) (vector work))
                                        (pack-reduced made))))
            (list-field-powers))))

(defparameter *scalar-edges*
  (list 0 1 (- *order* 1) *order* (+ *order* 1) (* 2 *order*) (- (* 15 *order*) 1)
        (1- (expt 2 252)) (expt 2 252) +largest+ (1- +largest+) (repeat-words #xFFFFFFFE)
        (expt 2 253) (- (expt 2 255) 8)))

(defun ask-for-scalar (low one two)
  (make-question (format nil "scalar ~(~X ~X ~X~)" low one two)
                 +scalars+
                 (list (pack-number low) (pack-number one) (pack-number two))
                 (pack-number (mod (+ low (* one two)) *order*))))

(defun list-scalar-edges ()
  (loop for one in *scalar-edges*
        append (loop for two in *scalar-edges*
                     append (loop for low in (list 0 1 (1- *order*) +largest+)
                                  collect (ask-for-scalar low one two)))))

(defun list-arithmetic-secrets ()
  (append (loop for (name work) in '(("multiply" 0) ("add_times" 2) ("subtract" 3)
                                     ("invert" 4) ("raise" 5) ("settle" 6))
                collect (let ((work work))
                          (make-secret (format nil "Field25519::~A" name)
                                       (lambda (filling)
                                         (make-probe +field+
                                                     (make-filling 32 filling)
                                                     (make-filling 32 (- 5 filling))
                                                     (vector work))))))
          (list (make-secret "Scalars25519::reduce_product"
                             (lambda (filling)
                               (make-probe +scalars+
                                           (make-filling 32 filling)
                                           (make-filling 32 (- 5 filling))
                                           (make-filling 32 filling)))))))

(provide :curve-arithmetic)
