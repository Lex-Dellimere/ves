;;;; The divider that the RP2040 has beside its cores. It takes 8 cycles.

(defpackage :rp2040-divider
  (:use :cl :words :core-state)
  (:export #:divider #:make-divider #:is-divider-offset #:read-divider #:write-divider))

(in-package :rp2040-divider)

(defconstant +cycles+ 8)

(defstruct divider
  (one 0 :type word)
  (two 0 :type word)
  (quotient 0 :type word)
  (remainder 0 :type word)
  (ready 0 :type cycle-count)
  (is-dirty nil :type boolean))

(defun is-divider-offset (offset)
  (<= #x60 offset #x78))

(defun divide (one two is-signed)
  "The chip gives all ones for a division by 0, or 1 when a number with a sign is below 0."
  (cond ((and (zerop two) is-signed (minusp one)) (values 1 one))
        ((zerop two) (values -1 one))
        (t (truncate one two))))

(defun start-division (divider core is-signed)
  (flet ((read-number (value)
           (if is-signed (to-signed value) value)))
    (multiple-value-bind (quotient remainder)
        (divide (read-number (divider-one divider)) (read-number (divider-two divider)) is-signed)
      (setf (divider-quotient divider) (to-word quotient))
      (setf (divider-remainder divider) (to-word remainder))
      (setf (divider-ready divider) (+ (core-cycles core) +cycles+))
      (setf (divider-is-dirty divider) t))))

(defun check-ready (divider core)
  (when (< (core-cycles core) (divider-ready divider))
    (stop-run "the divider is read ~D cycles too soon"
              (- (divider-ready divider) (core-cycles core)))))

(defun read-divider (divider core offset)
  (ecase offset
    ((#x60 #x68) (divider-one divider))
    ((#x64 #x6C) (divider-two divider))
    (#x70 (check-ready divider core)
     (setf (divider-is-dirty divider) nil)
     (divider-quotient divider))
    (#x74 (check-ready divider core)
     (divider-remainder divider))
    (#x78 (logior (if (< (core-cycles core) (divider-ready divider)) 0 1)
                  (if (divider-is-dirty divider) 2 0)))))

(defun write-divider (divider core offset value)
  (case offset
    ((#x60 #x68) (setf (divider-one divider) value))
    ((#x64 #x6C) (setf (divider-two divider) value))
    (#x70 (setf (divider-quotient divider) value))
    (#x74 (setf (divider-remainder divider) value))
    (t (stop-run "a write to ~A of the divider" (write-hex offset))))

  (when (< offset #x70)
    (start-division divider core (>= offset #x68))))
