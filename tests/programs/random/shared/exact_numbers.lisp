;;;; Floats as bits, decimal texts, and the float next to an exact number with ties to even.

(defpackage :exact-numbers
  (:use :cl)
  (:export #:round-to-double #:narrow-number
           #:single-bits #:double-bits #:single-from-bits #:double-from-bits
           #:decimal #:make-decimal #:decimal-is-negative #:decimal-magnitude
           #:read-decimal #:decimal-to-double))

(in-package :exact-numbers)

;; The magnitude is an exact number, :infinity or :no-number.
(defstruct decimal
  is-negative
  magnitude)

(defun find-binary-place (size)
  "The power of two that brings a positive exact number to 53 bits, down to that of the denormals."
  (let* ((guess (- (integer-length (numerator size)) (integer-length (denominator size)) 53))
         (place (if (>= (/ size (expt 2 guess)) (expt 2 53))
                    (1+ guess)
                    guess)))
    (max -1074 place)))

(defun round-positive (size)
  (let* ((place (find-binary-place size))
         (whole (round (/ size (expt 2 place)))))
    (if (> (+ place (integer-length whole)) 1024)
        sb-ext:double-float-positive-infinity
        (scale-float (coerce whole 'double-float) place))))

(defun round-to-double (number)
  "The double next to an exact number. SBCL's coerce rounds some of them the wrong way."
  (cond ((zerop number) 0d0)
        ((minusp number) (- (round-positive (- number))))
        (t (round-positive number))))

(defun narrow-number (number)
  "The double that holds the single next to a double."
  (sb-int:with-float-traps-masked (:overflow :invalid :inexact :underflow)
    (coerce (coerce number 'single-float) 'double-float)))

(defun single-bits (number)
  (sb-int:with-float-traps-masked (:overflow :invalid :inexact :underflow)
    (ldb (byte 32 0) (sb-kernel:single-float-bits (coerce number 'single-float)))))

(defun double-bits (number)
  (ldb (byte 64 0) (sb-kernel:double-float-bits number)))

(defun read-signed (bits width)
  (if (logbitp (1- width) bits)
      (- bits (ash 1 width))
      bits))

(defun single-from-bits (bits)
  "The double with the value of the single that has these bits."
  (sb-int:with-float-traps-masked (:invalid)
    (coerce (sb-kernel:make-single-float (read-signed bits 32)) 'double-float)))

(defun double-from-bits (bits)
  (sb-kernel:make-double-float (read-signed (ldb (byte 32 32) bits) 32)
                               (ldb (byte 32 0) bits)))

(defun is-letter-at (text place letters)
  (and (< place (length text))
       (find (char text place) letters)
       t))

(defun is-digit-at (text place)
  (and (< place (length text))
       (digit-char-p (char text place))
       t))

(defun find-digits-end (text start)
  "The place behind the digits from start. One underscore may stand between two digits."
  (loop with place = start
        do (cond
             ((is-digit-at text place)
              (incf place))
             ((and (> place start) (is-letter-at text place "_") (is-digit-at text (1+ place)))
              (incf place 2))
             (t (return place)))))

(defun take-digits (text start)
  "The digits from start, without underscores, and the place behind them."
  (let ((end (find-digits-end text start)))
    (values (remove #\_ (subseq text start end)) end)))

(defun digits-value (digits)
  (if (string= digits "")
      0
      (parse-integer digits)))

(defun take-mantissa (text start)
  "The exact value of digits with or without a point, and the place behind them, or nil."
  (multiple-value-bind (whole after-whole) (take-digits text start)
    (let ((has-point (is-letter-at text after-whole ".")))
      (multiple-value-bind (part end)
          (if has-point
              (take-digits text (1+ after-whole))
              (values "" after-whole))
        (unless (and (string= whole "") (string= part ""))
          (values (+ (digits-value whole)
                     (/ (digits-value part) (expt 10 (length part))))
                  end))))))

(defun take-exponent (text start)
  "The exponent from start and the place behind it, which is 0 and start without one."
  (if (not (is-letter-at text start "eE"))
      (values 0 start)
      (let* ((has-sign (is-letter-at text (1+ start) "+-"))
             (first-place (+ start (if has-sign 2 1))))
        (multiple-value-bind (digits end) (take-digits text first-place)
          (if (string= digits "")
              (values 0 start)
              (values (if (is-letter-at text (1+ start) "-")
                          (- (digits-value digits))
                          (digits-value digits))
                      end))))))

(defun read-number (text)
  "The exact value of a text without a sign, or nil."
  (multiple-value-bind (mantissa after-mantissa) (take-mantissa text 0)
    (when mantissa
      (multiple-value-bind (exponent end) (take-exponent text after-mantissa)
        (when (= end (length text))
          ;; Beyond 2000 every value is 0 or an infinity as a double, and huge powers take long.
          (* mantissa (expt 10 (max -2000 (min 2000 exponent)))))))))

(defun read-magnitude (text)
  (cond
    ((member text '("inf" "infinity") :test #'string-equal) :infinity)
    ((string-equal text "nan") :no-number)
    (t (read-number text))))

(defun read-decimal (text)
  "The number that float() of Python reads from a text, or nil when it takes none."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline #\Page) text))
         (has-sign (is-letter-at trimmed 0 "+-"))
         (magnitude (read-magnitude (subseq trimmed (if has-sign 1 0)))))
    (when magnitude
      (make-decimal :is-negative (is-letter-at trimmed 0 "-")
                    :magnitude magnitude))))

(defun decimal-to-double (decimal)
  (let ((magnitude (case (decimal-magnitude decimal)
                     (:infinity sb-ext:double-float-positive-infinity)
                     (:no-number (double-from-bits #x7FF8000000000000))
                     (t (round-to-double (decimal-magnitude decimal))))))
    (if (decimal-is-negative decimal)
        (- magnitude)
        magnitude)))
