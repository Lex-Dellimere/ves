;;;; What the operators of Ves give for whole numbers of 8 to 64 bits.

(defpackage :word-model
  (:use :cl)
  (:export #:*type-names* #:*operator-signs* #:find-width #:is-signed #:find-least #:find-most
           #:cut-number #:hold-number #:apply-operator #:compare-numbers))

(in-package :word-model)

(defparameter *type-widths*
  '(("u8" . 8) ("u16" . 16) ("u32" . 32) ("u64" . 64)
    ("i8" . 8) ("i16" . 16) ("i32" . 32) ("i64" . 64)))

(defparameter *type-names* (mapcar #'car *type-widths*))

(defparameter *operators*
  (list (cons "+%" #'+)
        (cons "-%" #'-)
        (cons "*%" #'*)
        (cons "^" #'logxor)
        (cons "&" #'logand)
        (cons "|" #'logior)))

(defparameter *operator-signs* (mapcar #'car *operators*))

(defparameter *comparisons*
  (list (cons "<" #'<)
        (cons "<=" #'<=)
        (cons ">" #'>)
        (cons "==" #'=)
        (cons "!=" #'/=)
        (cons ">=" #'>=)))

(defun find-entry (name entries)
  (or (cdr (assoc name entries :test #'string=))
      (error "no entry for ~a" name)))

(defun find-width (type)
  (find-entry type *type-widths*))

(defun is-signed (type)
  (char= (char type 0) #\i))

(defun find-most (type)
  (1- (ash 1 (if (is-signed type) (1- (find-width type)) (find-width type)))))

(defun find-least (type)
  (if (is-signed type)
      (- -1 (find-most type))
      0))

(defun cut-number (number type)
  "The value that a number has in a type after it wraps."
  (let* ((width (find-width type))
         (low (ldb (byte width 0) number)))
    (if (> low (find-most type))
        (- low (ash 1 width))
        low)))

(defun hold-number (number type)
  "The value of a sum that stops at the ends of its type."
  (max (find-least type) (min (find-most type) number)))

(defun apply-operator (sign one two)
  "The exact result, before it is cut to a type."
  (funcall (find-entry sign *operators*) one two))

(defun compare-numbers (sign one two)
  (funcall (find-entry sign *comparisons*) one two))
