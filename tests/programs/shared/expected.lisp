;;;; What the writers of expected.txt share: numbers of fixed size, sums, noise and the file.

(defpackage :ves-expected
  (:use :cl :ves-base)
  (:export #:mask-word #:read-signed #:limit-value #:mix-by-31 #:mix-by-prime #:shift-noise
           #:noise #:make-noise #:draw-noise #:make-single #:read-single-bits #:write-expected))

(in-package :ves-expected)

(defun mask-word (value)
  (ldb (byte 32 0) value))

(defun read-signed (value bits)
  (let ((low (ldb (byte bits 0) value)))
    (if (logbitp (1- bits) low)
        (- low (ash 1 bits))
        low)))

(defun limit-value (value low high)
  (max low (min high value)))

(defun mix-by-31 (total &rest values)
  (dolist (value values total)
    (setf total (mask-word (+ (* total 31) value)))))

(defun mix-by-prime (total &rest values)
  (dolist (value values total)
    (setf total (mask-word (* (logxor total (mask-word value)) 16777619)))))

(defun shift-noise (state)
  (let* ((left (logxor state (mask-word (ash state 13))))
         (right (logxor left (ash left -17))))
    (logxor right (mask-word (ash right 5)))))

(defstruct noise
  state)

(defun draw-noise (noise)
  "A number of 16 bits."
  (setf (noise-state noise) (mask-word (+ (* (noise-state noise) 1103515245) 12345)))

  (ash (noise-state noise) -16))

(defun make-single (value)
  "The value of the float of 32 bits next to the float of 64 bits next to the value."
  (rational (coerce (coerce value 'double-float) 'single-float)))

(defun read-single-bits (value)
  (mask-word (sb-kernel:single-float-bits
              (coerce (coerce value 'double-float) 'single-float))))

(defun write-expected (folder lines)
  (write-text (join-path folder "expected.txt") (format nil "~{~A~%~}exit 0~%" lines)))
