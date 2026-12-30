;;;; Whether a log line says the bool, whole number, float or fraction that the program logs.

(defpackage :logs-judge
  (:use :cl :word-model :exact-numbers)
  (:export #:logged #:make-logged #:logged-type #:logged-value #:logged-raw
           #:is-whole-type #:is-float-type #:find-bit-width #:find-raw
           #:is-right #:find-shortest #:count-digits #:judge-lines))

(in-package :logs-judge)

;; The value of a fraction is its whole number of steps.
(defstruct logged
  type
  value
  raw)

(defparameter *float-widths* '(("f32" . 32) ("f64" . 64)))

;; Each entry holds the name, the steps in one and the bits.
(defparameter *fraction-types*
  '(("fixed32" 65536 32) ("fraction16" 32768 16) ("fraction32" 2147483648 32)))

(defun find-fraction (type)
  (rest (assoc type *fraction-types* :test #'string=)))

(defun is-whole-type (type)
  (and (member type *type-names* :test #'string=) t))

(defun is-float-type (type)
  (and (assoc type *float-widths* :test #'string=) t))

(defun find-bit-width (type)
  (cond ((is-whole-type type) (find-width type))
        ((is-float-type type) (rest (assoc type *float-widths* :test #'string=)))
        (t (second (find-fraction type)))))

(defun find-raw (number type)
  "The bits of a double as a float of the type."
  (if (string= type "f32")
      (single-bits number)
      (double-bits number)))

(defun gives-steps (decimal type steps)
  (and (rationalp (decimal-magnitude decimal))
       (let ((product (* (decimal-to-double decimal) (first (find-fraction type)))))
         (and (not (sb-ext:float-infinity-p product))
              (= (round product) steps)))))

(defun reads-back (logged line)
  "Whether the text of a float or a fraction gives the same value back."
  (let ((decimal (read-decimal line))
        (type (logged-type logged)))
    (and decimal
         (if (is-float-type type)
             (= (find-raw (decimal-to-double decimal) type) (logged-raw logged))
             (gives-steps decimal type (logged-value logged))))))

(defun count-digits (line)
  (let* ((head (subseq line 0 (position #\e line)))
         (digits (string-trim "0" (remove-if (lambda (letter) (find letter "-.")) head))))
    (max (length digits) 1)))

(defun print-fixed (is-negative size places)
  "What %.Nf gives, with ties to even on the exact value."
  (let* ((digits (format nil "~v,'0d" (1+ places) (round (* size (expt 10 places)))))
         (point (- (length digits) places)))
    (format nil "~:[~;-~]~a~:[~;.~]~a"
            is-negative (subseq digits 0 point) (plusp places) (subseq digits point))))

(defun find-power-of-ten (size)
  "The power of ten of the first digit of a positive exact number."
  (if (>= size 1)
      (1- (length (princ-to-string (floor size))))
      (- (loop for power from 1
               when (>= (* size (expt 10 power)) 1)
                 return power))))

(defun round-to-digits (size places)
  "The digits of %.Ne as a whole number, and their power of ten."
  (if (zerop size)
      (values 0 0)
      (let* ((power (find-power-of-ten size))
             (number (round (* size (expt 10 (- places power))))))
        (if (= number (expt 10 (1+ places)))
            (values (expt 10 places) (1+ power))
            (values number power)))))

(defun print-exponential (is-negative size places)
  "What %.Ne gives, with ties to even on the exact value."
  (multiple-value-bind (number power) (round-to-digits size places)
    (let ((digits (format nil "~v,'0d" (1+ places) number)))
      (format nil "~:[~;-~]~a~:[~;.~]~ae~:[+~;-~]~2,'0d"
              is-negative (subseq digits 0 1) (plusp places) (subseq digits 1)
              (minusp power) (abs power)))))

(defun list-texts (logged)
  "The texts of the value with 0 to 16 places."
  (let ((value (logged-value logged))
        (type (logged-type logged)))
    (if (is-float-type type)
        (loop for places below 17
              collect (print-exponential (minusp (float-sign value))
                                         (abs (rational value))
                                         places))
        (loop with exact = (/ value (first (find-fraction type)))
              for places below 17
              collect (print-fixed (minusp exact) (abs exact) places)))))

(defun find-shortest (logged)
  "The nearest text with the fewest digits among those that give the value back."
  (find-if (lambda (text) (reads-back logged text))
           (list-texts logged)))

(defun read-exact (text)
  (let ((decimal (read-decimal text)))
    (when (and decimal (rationalp (decimal-magnitude decimal)))
      (if (decimal-is-negative decimal)
          (- (decimal-magnitude decimal))
          (decimal-magnitude decimal)))))

(defun is-short-enough (line short)
  (or (< (count-digits line) (count-digits short))
      (eql (read-exact line) (read-exact short))))

(defun is-right-fraction (logged line)
  (and (reads-back logged line)
       (is-short-enough line (find-shortest logged))))

(defun is-right (logged line)
  (let ((type (logged-type logged)))
    (cond
      ((string= type "bool")
       (string= line (princ-to-string (logged-raw logged))))
      ((is-whole-type type)
       (string= line (princ-to-string (logged-value logged))))
      (t (sb-int:with-float-traps-masked (:overflow :invalid :inexact :underflow)
           (is-right-fraction logged line))))))

(defun print-wrong-line (logged line)
  (let ((*read-default-float-format* 'double-float))
    (format nil "~a ~a stands there as '~a'" (logged-type logged) (logged-value logged) line)))

(defun judge-lines (logged-values lines)
  (if (/= (length lines) (length logged-values))
      (format nil "~d lines wanted and ~d there" (length logged-values) (length lines))
      (loop for logged in logged-values
            for line in lines
            unless (is-right logged line)
              return (print-wrong-line logged line))))
