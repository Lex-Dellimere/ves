;;;; The arithmetic of Crypto::Montgomery and Crypto::Numbers against Lisp's whole numbers.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :modular (merge-pathnames "../../models/modular.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../../models/p_256.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :prime-curve-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :prime-curve-arithmetic
  (:use :cl :octets :questions :groups :modular :seeded-random :prime-curve-works)
  (:import-from :p-256 #:*prime* #:*order* #:pack-numbers)
  (:export #:list-arithmetic #:list-arithmetic-secrets #:make-scalar-filling))

(in-package :prime-curve-arithmetic)

(defconstant +word-limit+ (expt 2 32))

(defconstant +add+ 0)
(defconstant +subtract+ 1)
(defconstant +multiply+ 2)
(defconstant +enter+ 3)
(defconstant +leave+ 4)
(defconstant +invert+ 5)
(defconstant +settle+ 6)
(defconstant +is-between+ 7)
(defconstant +is-equal+ 8)

(defparameter *prime-384* (+ (- (expt 2 384) (expt 2 128) (expt 2 96)) (expt 2 32) -1))

(defstruct modulus
  "limit is the first number that does not fit the words, and back its inverse."
  name number word-count limit back)

(defun describe-modulus (name number word-count)
  (let ((limit (expt +word-limit+ word-count)))
    (make-modulus :name name :number number :word-count word-count :limit limit
                  :back (invert-modulo limit number))))

(defparameter *order-modulus* (describe-modulus "order" *order* 8))

(defun find-size (modulus)
  (* 4 (modulus-word-count modulus)))

(defun pack-modulus (modulus)
  "The constants that Montgomery::Modulus holds, the lowest byte first."
  (let* ((number (modulus-number modulus))
         (limit (modulus-limit modulus))
         (constants (list number (mod limit number) (mod (* limit limit) number)))
         (last-word (mod (- (invert-modulo number +word-limit+)) +word-limit+)))
    (join-octets (join-list (loop for constant in constants
                                  collect (write-little constant (find-size modulus))))
                 (write-little last-word 4))))

(defun draw-number-of-edges (modulus source)
  "Each word is at an end of its range, one off it, or any."
  (let ((number (loop for place below (modulus-word-count modulus)
                      for any-word = (draw-below source +word-limit+)
                      for words = (list 0 1 (- +word-limit+ 2) (- +word-limit+ 1) any-word)
                      sum (ash (choose source words) (* 32 place)))))
    (mod number (modulus-number modulus))))

(defun list-edges (modulus source)
  "Forty numbers below the modulus."
  (let* ((number (modulus-number modulus))
         (found (list 0 1 2 (- number 1) (- number 2) (floor number 2)
                      (1- +word-limit+) +word-limit+)))
    (loop while (< (length found) 40)
          do (pushnew (draw-number-of-edges modulus source) found))

    (sort found #'<)))

(defun ask-for-step (modulus kind one two wanted)
  (let ((size (find-size modulus)))
    (make-question (format nil "~A step ~D on ~(~X and ~X~)" (modulus-name modulus) kind one two)
                   (if (= (modulus-word-count modulus) 8) +compute-8-words+ +compute-12-words+)
                   (list (pack-modulus modulus) (write-little one size) (write-little two size)
                         (vector kind))
                   (write-little wanted size))))

(defun answer-yes-or-no (modulus is-true)
  "A one in every word for a yes."
  (if is-true
      (loop for place below (modulus-word-count modulus)
            sum (ash 1 (* 32 place)))
      0))

(defun list-pair-steps (modulus one two)
  (let ((number (modulus-number modulus)))
    (list (ask-for-step modulus +add+ one two (mod (+ one two) number))
          (ask-for-step modulus +subtract+ one two (mod (- one two) number))
          (ask-for-step modulus +is-between+ one two (answer-yes-or-no modulus (< 0 one two)))
          (ask-for-step modulus +is-equal+ one two (answer-yes-or-no modulus (= one two))))))

(defun ask-for-inverse (modulus one)
  "The inverse of a number in the form of Montgomery. The one of 0 is 0."
  (let* ((number (modulus-number modulus))
         (plain (mod (* one (modulus-back modulus)) number))
         (inverse (if (zerop one) 0 (invert-modulo plain number))))
    (ask-for-step modulus +invert+ one 0 (mod (* inverse (modulus-limit modulus)) number))))

(defun list-products (modulus one numbers)
  (loop for two in numbers
        for product = (* one two (modulus-back modulus))
        collect (ask-for-step modulus +multiply+ one two
                              (mod product (modulus-number modulus)))))

(defun list-single-steps (modulus one)
  (let* ((number (modulus-number modulus))
         (entered (mod (* one (modulus-limit modulus)) number))
         (left (mod (* one (modulus-back modulus)) number)))
    (append (list (ask-for-step modulus +enter+ one 0 entered)
                  (ask-for-step modulus +leave+ one 0 left))
            (when (< one (* 2 number))
              (list (ask-for-step modulus +settle+ one 0 (mod one number)))))))

(defun list-steps (modulus source)
  (let* ((numbers (list-edges modulus source))
         (limit (modulus-limit modulus))
         (number (modulus-number modulus))
         (wide (list* (- limit 1) (- limit 2) number (+ number 1) numbers)))
    (append (loop for one in numbers
                  append (loop for two in numbers
                               append (list-pair-steps modulus one two))
                  collect (ask-for-inverse modulus one))
            (loop for one in wide
                  append (list-products modulus one numbers)
                  append (list-single-steps modulus one)))))

(defun list-arithmetic ()
  (let ((source (make-chance 256)))
    (append (list-steps (describe-modulus "prime" *prime* 8) source)
            (list-steps *order-modulus* source)
            (list-steps (describe-modulus "384" *prime-384* 12) source))))

(defun make-scalar-filling (filling)
  "Scalars in range: the lowest, the highest, one high bit, then mixed ones."
  (if (< filling 3)
      (pack-numbers (elt (list 1 (1- *order*) (expt 2 255)) filling))
      (join-octets (vector filling) (make-filling 31 filling))))

(defun make-arithmetic-secret (name kind)
  (make-secret name
               (lambda (filling)
                 (make-probe +compute-8-words+
                             (pack-modulus *order-modulus*)
                             (make-scalar-filling filling)
                             (make-scalar-filling (- 5 filling))
                             (vector kind)))))

(defun list-arithmetic-secrets ()
  (list (make-arithmetic-secret "Montgomery add" +add+)
        (make-arithmetic-secret "Montgomery subtract" +subtract+)
        (make-arithmetic-secret "Montgomery multiply" +multiply+)
        (make-arithmetic-secret "Montgomery invert" +invert+)
        (make-arithmetic-secret "Numbers is_between" +is-between+)))

(provide :prime-curve-arithmetic)
