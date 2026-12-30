;;;; The float formats, and the rounding of exact fractions to them.
(defpackage :formats
  (:use :common-lisp)
  (:export #:all-formats #:bits-infinity #:exact-value #:format-fraction-bits #:format-infinity
           #:format-largest-field #:format-of-size #:format-sign #:format-size #:has-sign
           #:is-infinity #:is-not-a-number #:is-number #:is-zero #:not-a-number #:other-format
           #:round-to-bits #:round-to-whole #:size-bits))

(in-package :formats)

(defstruct (binary-format (:conc-name format-))
  size
  fraction-bits)

(defparameter *single* (make-binary-format :size 4 :fraction-bits 23))
(defparameter *double* (make-binary-format :size 8 :fraction-bits 52))

(defun all-formats ()
  (list *single* *double*))

(defun format-of-size (size)
  "SIZE is in bytes."
  (if (= size 4)
      *single*
      *double*))

(defun other-format (form)
  (format-of-size (- 12 (format-size form))))

(defun format-sign (form)
  (ash 1 (1- (* 8 (format-size form)))))

(defun format-largest-field (form)
  "The power field of an infinity."
  (1- (ash 1 (- (* 8 (format-size form)) 1 (format-fraction-bits form)))))

(defun format-infinity (form)
  (ash (format-largest-field form) (format-fraction-bits form)))

(defun not-a-number (form)
  (logior (format-infinity form) (ash 1 (1- (format-fraction-bits form)))))

(defun lowest-power (form)
  "The power of two of the lowest bit of the smallest floats."
  (- 1 (ash (format-largest-field form) -1) (format-fraction-bits form)))

(defun size-bits (bits form)
  "The bits without the sign."
  (logand bits (1- (format-sign form))))

(defun has-sign (bits form)
  (logtest bits (format-sign form)))

(defun is-not-a-number (bits form)
  (> (size-bits bits form) (format-infinity form)))

(defun is-infinity (bits form)
  (= (size-bits bits form) (format-infinity form)))

(defun is-zero (bits form)
  (zerop (size-bits bits form)))

(defun is-number (bits form)
  (< (size-bits bits form) (format-infinity form)))

(defun bits-infinity (is-negative form)
  (logior (if is-negative (format-sign form) 0) (format-infinity form)))

(defun exact-value (bits form)
  (let* ((fraction-bits (format-fraction-bits form))
         (field (ldb (byte (- (* 8 (format-size form)) 1 fraction-bits) fraction-bits) bits))
         (fraction (ldb (byte fraction-bits 0) bits))
         (size (if (zerop field)
                   fraction
                   (logior fraction (ash 1 fraction-bits))))
         (value (* size (expt 2 (+ (lowest-power form) (max (1- field) 0))))))
    (if (has-sign bits form)
        (- value)
        value)))

(defun goes-up (is-negative whole twice-rest unit rounding)
  "Whether a size with a rest rounds away from zero. ROUNDING is :nearest, :down or :up."
  (cond ((zerop twice-rest) nil)
        ((eq rounding :nearest) (or (> twice-rest unit)
                                    (and (= twice-rest unit) (oddp whole))))
        (t (eq is-negative (eq rounding :down)))))

(defun round-size (size is-negative rounding)
  "The whole number that an exact size rounds to."
  (multiple-value-bind (whole rest) (floor (numerator size) (denominator size))
    (if (goes-up is-negative whole (* 2 rest) (denominator size) rounding)
        (1+ whole)
        whole)))

(defun round-to-whole (value rounding)
  (let ((whole (round-size (abs value) (minusp value) rounding)))
    (if (minusp value)
        (- whole)
        whole)))

(defun highest-power (size)
  "The power of two at or below a size above zero."
  (let ((power (- (integer-length (numerator size)) (integer-length (denominator size)))))
    (if (< size (expt 2 power))
        (1- power)
        power)))

(defun overflow-bits (is-negative form rounding)
  "An infinity, or the largest number when the rounding goes toward zero."
  (let ((stops (and (not (eq rounding :nearest))
                    (not (eq is-negative (eq rounding :down)))))
        (infinity (bits-infinity is-negative form)))
    (if stops
        (1- infinity)
        infinity)))

(defun join-parts (is-negative whole unit form rounding)
  "The bits of WHOLE * 2^UNIT, where WHOLE has at most the bits of the format."
  (let ((sign (if is-negative (format-sign form) 0))
        (fraction-bits (format-fraction-bits form))
        (field (1+ (- unit (lowest-power form)))))
    (cond ((zerop (ash whole (- fraction-bits))) (logior sign whole))
          ((>= field (format-largest-field form)) (overflow-bits is-negative form rounding))
          (t (logior sign
                     (ash field fraction-bits)
                     (- whole (ash 1 fraction-bits)))))))

(defun round-to-bits (value form rounding &key is-negative-zero)
  "The bits of the float that VALUE rounds to. The sign of a zero comes from IS-NEGATIVE-ZERO."
  (if (zerop value)
      (if is-negative-zero (format-sign form) 0)
      (let* ((is-negative (minusp value))
             (size (abs value))
             (unit (max (- (highest-power size) (format-fraction-bits form))
                        (lowest-power form)))
             (whole (round-size (/ size (expt 2 unit)) is-negative rounding)))
        (if (zerop (ash whole (- (1+ (format-fraction-bits form)))))
            (join-parts is-negative whole unit form rounding)
            (join-parts is-negative (ash whole -1) (1+ unit) form rounding)))))
