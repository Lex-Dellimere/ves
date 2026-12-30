;;;; Floats of 64 bits as whole numbers, exact results and hard operands.

(defpackage :exact-floats
  (:use :cl)
  (:export #:find-exact #:draw-float))

(in-package :exact-floats)

(defparameter *chance* (make-random-state t))
(defparameter *lost* #x7FF8000000000000)
(defparameter *endless* (ash 2047 52))

(defun with-sign (is-negative value)
  (if is-negative (logior (ash 1 63) value) value))

(defun is-lost (float)
  (> (ldb (byte 63 0) float) (ash 2047 52)))

(defun is-endless (float)
  (= (ldb (byte 63 0) float) (ash 2047 52)))

(defun is-negative (float)
  (logbitp 63 float))

(defun value-of (float)
  "The exact value of a number."
  (let* ((power (ldb (byte 11 52) float))
         (low (ldb (byte 52 0) float))
         (size (if (zerop power) low (logior low (ash 1 52))))
         (value (* size (expt 2 (- (max power 1) 1075)))))
    (if (is-negative float) (- value) value)))

(defun power-of (value)
  "The largest whole number whose power of 2 is at most the value."
  (let ((guess (- (integer-length (numerator value)) (integer-length (denominator value)))))
    (if (< value (expt 2 guess)) (1- guess) guess)))

(defun round-value (value is-negative)
  "The float nearest to a value of zero or more, ties to even."
  (let ((sign (if is-negative (ash 1 63) 0)))
    (if (zerop value)
        sign
        (let* ((unit (max -1074 (- (power-of value) 52)))
               (size (round value (expt 2 unit)))
               (bits (+ size (ash (+ unit 1074) 52))))
          (logior sign (min bits *endless*))))))

(defun find-sum (left right)
  (cond ((or (is-lost left) (is-lost right)) *lost*)
        ((and (is-endless left) (is-endless right)) (if (= left right) left *lost*))
        ((is-endless left) left)
        ((is-endless right) right)
        (t (let ((sum (+ (value-of left) (value-of right))))
             (round-value (abs sum)
                          (if (zerop sum)
                              (and (is-negative left) (is-negative right))
                              (minusp sum)))))))

(defun is-zero (float)
  (zerop (ldb (byte 63 0) float)))

(defun find-product (left right)
  (let ((sign (not (eq (is-negative left) (is-negative right))))
        (is-open (or (is-endless left) (is-endless right))))
    (cond ((or (is-lost left) (is-lost right)) *lost*)
          ((and is-open (or (is-zero left) (is-zero right))) *lost*)
          (is-open (with-sign sign *endless*))
          (t (round-value (abs (* (value-of left) (value-of right))) sign)))))

(defun find-quotient (left right)
  (let ((sign (not (eq (is-negative left) (is-negative right)))))
    (cond ((or (is-lost left) (is-lost right)) *lost*)
          ((and (is-endless left) (is-endless right)) *lost*)
          ((and (is-zero left) (is-zero right)) *lost*)
          ((or (is-endless left) (is-zero right)) (with-sign sign *endless*))
          ((is-endless right) (with-sign sign 0))
          (t (round-value (abs (/ (value-of left) (value-of right))) sign)))))

(defun find-root (float)
  (cond ((is-lost float) *lost*)
        ((is-zero float) float)
        ((is-negative float) *lost*)
        ((is-endless float) float)
        (t (let* ((value (value-of float))
                  (half (floor (power-of value) 2))
                  (square (* value (expt 2 (- 140 (* 2 half)))))
                  (low (isqrt (floor square)))
                  (rest (if (= (* low low) square) 0 1/2)))
             (round-value (* (+ low rest) (expt 2 (- half 70))) nil)))))

(defun find-exact (operation left right)
  (ecase operation
    (:add (find-sum left right))
    (:subtract (find-sum left (logxor right (ash 1 63))))
    (:multiply (find-product left right))
    (:divide (find-quotient left right))
    (:square-root (find-root left))))

(defun draw-low ()
  "The 52 lower bits of a float, often with long runs of equal bits."
  (let ((low (random (ash 1 52) *chance*))
        (short (random 53 *chance*)))
    (case (random 5 *chance*)
      (0 (ash low (- short)))
      (1 (- (ash 1 52) 1 (ash low (- short))))
      (2 (ash (ash low (- short)) short))
      (t low))))

(defun draw-power ()
  (case (random 8 *chance*)
    (0 (random 4 *chance*))
    (1 (- 2047 (random 4 *chance*)))
    (2 (+ 50 (random 12 *chance*)))
    (3 (random 2048 *chance*))
    (t (+ 1000 (random 50 *chance*)))))

(defun draw-float ()
  (with-sign (zerop (random 2 *chance*))
    (case (random 24 *chance*)
      (0 0)
      (1 *endless*)
      (2 (+ *endless* 1 (random (1- (ash 1 52)) *chance*)))
      (t (logior (ash (draw-power) 52) (draw-low))))))
