;;;; Numbers of each kind as a program in Ves writes them.

(defpackage :numbers-text
  (:use :cl :numbers-model)
  (:export #:print-whole #:print-float #:print-scaled #:print-literal #:keep-wrap))

(in-package :numbers-text)

(defun print-whole (value)
  (if (minusp value)
      (format nil "(~d)" value)
      (format nil "~d" value)))

(defun find-decimal-power (size)
  "The power of ten of the first digit of a positive rational."
  (let ((power (floor (* (- (integer-length (numerator size))
                            (integer-length (denominator size)))
                         30103)
                      100000)))
    (loop while (>= size (expt 10 (1+ power)))
          do (incf power))

    (loop while (< size (expt 10 power))
          do (decf power))

    power))

(defun choose-nearest (candidates size step)
  "The candidate whose multiple of step is closest to size, and the even one of two."
  (first (sort (copy-list candidates)
               (lambda (one two)
                 (let ((first-gap (abs (- (* one step) size)))
                       (second-gap (abs (- (* two step) size))))
                   (or (< first-gap second-gap)
                       (and (= first-gap second-gap) (evenp one))))))))

(defun find-digits-of-length (value size count)
  "A decimal of count digits that reads back as value, as its digits and its power, or nil."
  (let* ((power (- (find-decimal-power size) count -1))
         (step (expt 10 power))
         (low (floor size step))
         (candidates (remove-if-not (lambda (digits)
                                      (= (round-to-float (* digits step) 64) value))
                                    (list low (1+ low)))))
    (when candidates
      (cons (choose-nearest candidates size step) power))))

(defun find-shortest-decimal (value)
  "The digits of the shortest decimal for a positive float, and the power of the first one."
  (let* ((size (rational value))
         (found (loop for count from 1
                      thereis (find-digits-of-length value size count)))
         (digits (format nil "~d" (car found))))
    (values (string-right-trim "0" digits)
            (+ (cdr found) (length digits) -1))))

(defun print-with-power (digits power)
  (format nil "~a~@[.~a~]e~:[~;-~]~2,'0d"
          (subseq digits 0 1)
          (when (> (length digits) 1)
            (subseq digits 1))
          (minusp power)
          (abs power)))

(defun print-with-point (digits point)
  "The digits with the point behind as many of them as point says."
  (let ((count (length digits)))
    (cond
      ((<= point 0)
       (format nil "0.~a~a" (make-string (- point) :initial-element #\0) digits))
      ((>= point count)
       (format nil "~a~a.0" digits (make-string (- point count) :initial-element #\0)))
      (t
       (format nil "~a.~a" (subseq digits 0 point) (subseq digits point))))))

(defun print-decimal (value)
  "A positive float as Python prints it, without the plus sign of a power."
  (multiple-value-bind (digits power) (find-shortest-decimal value)
    (if (< -5 power 16)
        (print-with-point digits (1+ power))
        (print-with-power digits power))))

(defun print-size (size)
  (cond
    ((is-infinite size) "inf")
    ((zerop size) "0.0")
    (t (print-decimal size))))

(defun print-float (value)
  "A double float as text, in parentheses when it has a minus sign."
  (cond
    ((is-not-a-number value) "nan")
    ((is-minus value) (format nil "(-~a)" (print-size (- value))))
    (t (print-size value))))

(defun print-scaled (value scale)
  "The exact decimal digits of value / 2^scale."
  (multiple-value-bind (whole left) (floor (abs value) (ash 1 scale))
    (let* ((fraction (ash (* left (expt 10 scale)) (- scale)))
           (digits (string-right-trim "0" (format nil "~v,'0d" scale fraction)))
           (text (format nil "~d.~a" whole (if (string= digits "") "0" digits))))
      (if (minusp value)
          (format nil "(-~a)" text)
          text))))

(defun keep-wrap (text kind)
  "A result of +%, -% or *% goes into a wider type only through as (V0507)."
  (if (< (number-kind-bits kind) 64)
      (format nil "(~a as ~a)" text (number-kind-name kind))
      text))

(defun print-literal (value kind)
  (cond
    ((is-float-kind kind) (print-float value))
    ((plusp (number-kind-scale kind)) (print-scaled value (number-kind-scale kind)))
    (t (print-whole value))))
