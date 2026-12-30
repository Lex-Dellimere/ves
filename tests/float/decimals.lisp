;;;; Judges the text of a float: it has to read back, be the shortest and lie closest.
(defpackage :decimals
  (:use :cl :ves-base :formats)
  (:export #:is-written-well #:write-shortest))

(in-package :decimals)

(defstruct decimal
  "The value whole * 10^power."
  whole
  power)

(defun is-digits (text)
  (and (string/= text "") (every #'digit-char-p text)))

(defun split-once (text separator)
  "The part before the separator and the part after it, or NIL if there is none."
  (let ((place (search separator text)))
    (if place
        (values (subseq text 0 place) (subseq text (+ place (length separator))))
        (values text nil))))

(defun parse-power (text)
  (cond ((null text) 0)
        ((is-digits text) (parse-integer text))
        ((and (starts-with "-" text) (is-digits (subseq text 1))) (parse-integer text))))

(defun drop-zeros (whole power)
  (loop while (and (plusp whole) (zerop (mod whole 10)))
        do (setf whole (floor whole 10))
           (incf power))

  (make-decimal :whole whole :power power))

(defun parse-decimal (text)
  "A text such as 12, 1.5 or 2.5e-7 without a sign, or NIL when it is written in another way."
  (multiple-value-bind (number power-text) (split-once text "e")
    (multiple-value-bind (front back) (split-once number ".")
      (let ((power (parse-power power-text)))
        (when (and power (is-digits front) (or (null back) (is-digits back)))
          (drop-zeros (parse-integer (concatenate 'string front back))
                      (- power (length back))))))))

(defun decimal-value (whole power)
  (* whole (expt 10 power)))

(defun reads-back (bits form whole power)
  (= (round-to-bits (decimal-value whole power) form :nearest) bits))

(defun has-shorter (bits form decimal)
  "Whether a decimal with one digit less reads back to the same float."
  (let ((whole (decimal-whole decimal))
        (power (1+ (decimal-power decimal))))
    (when (>= whole 10)
      (let ((low (floor whole 10)))
        (or (reads-back bits form low power)
            (reads-back bits form (1+ low) power))))))

(defun has-closer (bits form decimal)
  "Whether a neighbour with as many digits reads back too and lies closer to the float."
  (let* ((power (decimal-power decimal))
         (value (exact-value bits form)))
    (flet ((distance (whole)
             (abs (- (decimal-value whole power) value))))
      (loop with whole = (decimal-whole decimal)
            for near in (list (1- whole) (1+ whole))
              thereis (and (/= near 0)
                           (reads-back bits form near power)
                           (< (distance near) (distance whole)))))))

(defun is-size-written-well (bits form text)
  (let ((decimal (parse-decimal text)))
    (cond ((null decimal) nil)
          ((zerop bits) (zerop (decimal-whole decimal)))
          (t (and (reads-back bits form (decimal-whole decimal) (decimal-power decimal))
                  (not (has-shorter bits form decimal))
                  (not (has-closer bits form decimal)))))))

(defun is-written-well (bits form text)
  "Whether TEXT is the right one for a float."
  (let ((sign (if (has-sign bits form) "-" "")))
    (cond ((is-not-a-number bits form) (string= text "not a number"))
          ((is-infinity bits form) (string= text (concatenate 'string sign "infinity")))
          (t (and (starts-with sign text)
                  (is-size-written-well (size-bits bits form)
                                        form
                                        (subseq text (length sign))))))))

(defun make-double (bits)
  "The f64 with these bits, whose sign bit has to be clear."
  (sb-kernel:make-double-float (ldb (byte 32 32) bits) (ldb (byte 32 0) bits)))

(defun make-zeros (count)
  (make-string count :initial-element #\0))

(defun write-plainly (digits point)
  "Digits with a point after so many of them, which may lie outside."
  (let ((count (length digits)))
    (cond ((<= point 0) (format nil "0.~A~A" (make-zeros (- point)) digits))
          ((>= point count) (format nil "~A~A.0" digits (make-zeros (- point count))))
          (t (format nil "~A.~A" (subseq digits 0 point) (subseq digits point))))))

(defun write-with-power (digits power)
  (format nil "~A~@[.~A~]e~D"
          (char digits 0)
          (when (> (length digits) 1)
            (subseq digits 1))
          power))

(defun find-point (value)
  "The lowest power of ten above a value below one."
  (loop for power from 0 downto -400
        when (>= value (expt 10 (1- power)))
          return power))

(defun search-digits (bits)
  "The shortest digits of a subnormal f64, and where the point stands. All these floats have the
same distance, so the nearest decimal with so many digits reads back if any does."
  (let* ((form (format-of-size 8))
         (value (exact-value bits form))
         (point (find-point value)))
    (loop for count from 1 to 17
          for power = (- point count)
          for whole = (round value (expt 10 power))
          when (reads-back bits form whole power)
            return (let* ((decimal (drop-zeros whole power))
                          (digits (format nil "~D" (decimal-whole decimal))))
                     (values (+ (length digits) (decimal-power decimal)) digits)))))

(defun settle-tie (bits point digits)
  "Two decimals may lie equally close to a float. SBCL takes the upper one, and Ves the even one
if it reads back."
  (let* ((form (format-of-size 8))
         (whole (parse-integer digits))
         (power (- point (length digits))))
    (if (and (oddp whole)
             (= (decimal-value (- whole 1/2) power) (exact-value bits form))
             (reads-back bits form (1- whole) power))
        (format nil "~D" (1- whole))
        digits)))

(defun find-digits (bits)
  "SBCL has the digits of all but the subnormal floats, of which it writes too many."
  (if (< bits (ash 1 52))
      (search-digits bits)
      (multiple-value-bind (point digits) (sb-impl::flonum-to-digits (make-double bits))
        (values point (settle-tie bits point digits)))))

(defun write-shortest (bits)
  "The text for the bits of an f64 that is a number, found without the way that Ves takes."
  (let ((size (ldb (byte 63 0) bits))
        (sign (if (logbitp 63 bits) "-" "")))
    (if (zerop size)
        (format nil "~A0.0" sign)
        (multiple-value-bind (point digits) (find-digits size)
          (format nil "~A~A"
                  sign
                  (if (<= -3 point 16)
                      (write-plainly digits point)
                      (write-with-power digits (1- point))))))))
