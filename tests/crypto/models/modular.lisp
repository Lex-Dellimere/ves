;;;; Powers and inverses of whole numbers modulo another.

(defpackage :modular
  (:use :cl)
  (:export #:raise-modulo #:invert-modulo))

(in-package :modular)

(defun raise-modulo (base exponent modulus)
  (let ((power 1)
        (square (mod base modulus)))
    (dotimes (bit (integer-length exponent) power)
      (when (logbitp bit exponent)
        (setf power (mod (* power square) modulus)))

      (setf square (mod (* square square) modulus)))))

(defun invert-modulo (number modulus)
  "The inverse of a number that shares no factor with the modulus."
  (loop with (last-factor factor) = '(0 1)
        for divisor = modulus then rest
        and rest = (mod number modulus) then (mod divisor rest)
        until (zerop rest)
        do (psetf last-factor factor
                  factor (- last-factor (* factor (floor divisor rest))))
        finally (assert (= divisor 1))
                (return (mod last-factor modulus))))

(provide :modular)
