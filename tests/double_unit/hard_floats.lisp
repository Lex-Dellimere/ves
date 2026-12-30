;;;; Pairs of floats whose product, quotient or root lies next to a point at which rounding turns.

(defpackage :hard-floats
  (:use :cl :exact-floats)
  (:export #:draw-hard-pair))

(in-package :hard-floats)

(defparameter *chance* (make-random-state t))

(defconstant +least+ (ash 1 52) "The smallest fraction of 53 bits, as a whole number.")

(defun draw-odd ()
  (logior 1 +least+ (random +least+ *chance*)))

(defun invert (odd bits)
  "The number whose product with an odd one leaves 1 behind the last so many bits."
  (let ((found odd))
    (loop repeat 6
          do (setf found (ldb (byte bits 0) (* found (- 2 (* odd found))))))

    found))

(defun draw-rest ()
  "A small distance from the turning point, often with zeros at its end."
  (let ((size (ash (logior 1 (random 64 *chance*)) (random 40 *chance*))))
    (if (zerop (random 2 *chance*)) size (- size))))

(defun make-float (fraction power)
  (logior (ash power 52) (ldb (byte 52 0) fraction)))

(defun is-fraction (number)
  (<= +least+ number (1- (* 2 +least+))))

(defun draw-power ()
  (+ 900 (random 200 *chance*)))

(defun draw-product ()
  "The product of the fractions ends in a half of its last place, and the rest. bits is how many
bits fall away."
  (loop with bits = (+ 52 (random 2 *chance*))
        for left = (draw-odd)
        for low = (ldb (byte bits 0) (* (+ (ash 1 (1- bits)) (draw-rest)) (invert left bits)))
        for right = (if (= bits 52) (+ low +least+) low)
        when (and (is-fraction right) (= (integer-length (* left right)) (+ 53 bits)))
          return (list (make-float left (draw-power)) (make-float right (draw-power)))))

(defun draw-quotient ()
  "The quotient is an odd number of 54 bits, and the rest over the divisor."
  (loop for right = (draw-odd)
        for rest = (logior 1 (draw-rest))
        for turn = (ldb (byte 54 0) (* (- rest) (invert right 54)))
        for left = (/ (+ (* turn right) rest) (ash 1 54))
        when (is-fraction left)
          return (list (make-float left (draw-power)) (make-float right (draw-power)))))

(defun find-odd-root (square bits)
  "An odd number whose square ends in the same bits as one that leaves 1 after a division by 8."
  (loop with root = 1
        for bit from 3 below bits
        do (when (logbitp bit (- (* root root) square))
             (incf root (ash 1 (1- bit))))
        finally (return root)))

(defun draw-root ()
  "The root is an odd number of 54 bits, less the rest over twice the root."
  (loop for bits = (+ 54 (random 2 *chance*))
        for rest = (1+ (* 8 (- (random 4096 *chance*) 2048)))
        for low = (find-odd-root rest bits)
        for turn = (logior (ldb (byte 53 0) low) (ash 1 53))
        for value = (- (* turn turn) rest)
        for fraction = (ash value (- bits))
        when (and (zerop (ldb (byte bits 0) value)) (is-fraction fraction))
          return (list (make-float fraction (+ 1021 (* 2 (random 20 *chance*)) (mod bits 2)))
                       (make-float (draw-odd) (draw-power)))))

(defun draw-hard-pair (operation)
  "A list of two floats. A sum gets two of any size."
  (ecase operation
    (:add (list (draw-float) (draw-float)))
    (:multiply (draw-product))
    (:divide (draw-quotient))
    (:square-root (draw-root))))
