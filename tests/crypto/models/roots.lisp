;;;; Roots of whole numbers, cut to a whole number.

(defpackage :roots
  (:use :cl)
  (:export #:find-root))

(in-package :roots)

(defun find-root (number degree)
  "The largest whole number whose power is not above number."
  (let ((low 0)
        (high (ash 1 (ceiling (integer-length number) degree))))
    (loop while (< low high)
          do (let ((middle (ceiling (+ low high) 2)))
               (if (<= (expt middle degree) number)
                   (setf low middle)
                   (setf high (1- middle)))))

    low))

(provide :roots)
