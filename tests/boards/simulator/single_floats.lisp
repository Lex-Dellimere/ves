;;;; Calculations with single precision numbers, given and returned as their 32 bits.
;;;; They need the float traps of Lisp masked, as with-plain-floats does.

(defpackage :single-floats
  (:use :cl :words)
  (:export #:with-plain-floats #:+sign+ #:flip-sign
           #:add-singles #:multiply-singles #:divide-singles #:fuse-singles #:find-root
           #:choose-single #:compare-singles #:round-single
           #:convert-to-integer #:convert-from-integer))

(in-package :single-floats)

(defconstant +sign+ #x80000000)
(defconstant +infinity+ #x7F800000)
(defconstant +no-number+ #x7FC00000)

(defmacro with-plain-floats (&body body)
  `(sb-int:with-float-traps-masked (:overflow :underflow :invalid :divide-by-zero :inexact)
     ,@body))

(declaim (inline is-no-number flip-sign to-double from-double))

(defun is-no-number (bits)
  (declare (type word bits))
  (> (logand bits #x7FFFFFFF) +infinity+))

(defun is-infinite (bits)
  (declare (type word bits))
  (= (logand bits #x7FFFFFFF) +infinity+))

(defun flip-sign (bits)
  (declare (type word bits))
  (logxor bits +sign+))

(defun to-single (bits)
  (declare (type word bits))
  (sb-kernel:make-single-float (to-signed bits)))

(defun to-double (bits)
  (coerce (the single-float (to-single bits)) 'double-float))

(defun from-double (number)
  "Rounds once to the nearest single. A double holds enough bits for the first rounding to do no
harm to a sum, a product, a quotient or a root of two singles."
  (declare (type double-float number))

  (let ((bits (to-word (sb-kernel:single-float-bits (coerce number 'single-float)))))
    (if (is-no-number bits)
        +no-number+
        bits)))

(defun quiet-first (&rest values)
  "The first value that is no number, in its quiet form."
  (logior (find-if #'is-no-number values) #x400000))

(defun add-singles (one two)
  (declare (type word one two))

  (if (or (is-no-number one) (is-no-number two))
      (quiet-first two one)
      (from-double (+ (to-double one) (to-double two)))))

(defun multiply-singles (one two)
  (declare (type word one two))

  (if (or (is-no-number one) (is-no-number two))
      (quiet-first one two)
      (from-double (* (to-double one) (to-double two)))))

(defun divide-singles (one two)
  (declare (type word one two))

  (if (or (is-no-number one) (is-no-number two))
      (quiet-first one two)
      (from-double (/ (to-double one) (to-double two)))))

(defun find-root (bits)
  (declare (type word bits))

  (cond ((is-no-number bits) (quiet-first bits))
        ((zerop (logand bits #x7FFFFFFF)) bits)
        ((logbitp 31 bits) +no-number+)
        (t (from-double (sqrt (the (double-float 0d0) (to-double bits)))))))

(defun find-power (number)
  "The largest power of two that is no larger than a positive ratio."
  (let ((power (- (integer-length (numerator number)) (integer-length (denominator number)))))
    (if (> (expt 2 power) number)
        (1- power)
        power)))

(defun round-ratio (number)
  "The nearest single to an exact number that is not zero."
  (let* ((sign (if (minusp number) +sign+ 0))
         (size (abs number))
         (power (max (find-power size) -126))
         (whole (round (/ size (expt 2 (- power 23)))))
         (encoded (+ (ash (+ power 126) 23) whole)))
    (logior sign (min encoded +infinity+))))

(defun fuse-numbers (one two more)
  (let* ((product (* (rational (to-single one)) (rational (to-single two))))
         (total (+ product (rational (to-single more)))))
    (cond ((/= total 0) (round-ratio total))
          ((/= product 0) 0)
          (t (logand (logxor one two) more +sign+)))))

(defun fuse-singles (one two more)
  "One times two and more, rounded once."
  (declare (type word one two more))

  (cond ((or (is-no-number one) (is-no-number two) (is-no-number more))
         (quiet-first more one two))
        ((or (is-infinite one) (is-infinite two) (is-infinite more))
         (from-double (+ (* (to-double one) (to-double two)) (to-double more))))
        (t (fuse-numbers one two more))))

(defun is-below (one two)
  "Whether one number is smaller than another, where -0 lies below +0."
  (let ((first (to-single one))
        (second (to-single two)))
    (or (< first second)
        (and (= first second) (> one two) (= two 0)))))

(defun choose-single (one two wants-smaller)
  "The smaller or the larger of two numbers. A number wins against none."
  (cond ((and (is-no-number one) (is-no-number two)) (quiet-first one two))
        ((is-no-number one) two)
        ((is-no-number two) one)
        ((eq (is-below one two) wants-smaller) one)
        (t two)))

(defun compare-singles (one two)
  "The four highest bits of FPSCR."
  (declare (type word one two))

  (if (or (is-no-number one) (is-no-number two))
      #b0011
      (let ((first (to-single one))
            (second (to-single two)))
        (cond ((= first second) #b0110)
              ((< first second) #b1000)
              (t #b0010)))))

(defun convert-to-integer (bits is-signed rounds-to-zero)
  "The nearest number of 32 bits, as a word."
  (let ((low (if is-signed (- (expt 2 31)) 0))
        (high (if is-signed (1- (expt 2 31)) (1- (expt 2 32)))))
    (flet ((hold (number)
             (to-word (max low (min high number)))))
      (cond ((is-no-number bits) 0)
            ((is-infinite bits) (hold (if (logbitp 31 bits) low high)))
            (rounds-to-zero (hold (truncate (rational (to-single bits)))))
            (t (hold (round (rational (to-single bits)))))))))

(defun convert-from-integer (number)
  (declare (type (signed-byte 33) number))
  (from-double (coerce number 'double-float)))

(defun round-single (bits rounds-to-zero)
  "The whole number beside a single, as a single."
  (declare (type word bits))

  (if (or (is-no-number bits) (is-infinite bits))
      bits
      (let* ((number (rational (to-single bits)))
             (whole (if rounds-to-zero (truncate number) (round number))))
        (if (zerop whole)
            (logand bits +sign+)
            (round-ratio whole)))))
