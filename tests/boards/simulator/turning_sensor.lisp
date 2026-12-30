;;;; The motion sensor MPU-6050 on I2C, as far as programs ask it. It sleeps after its power comes
;;;; on, and gives zeros until it is told to wake.

(defpackage :turning-sensor
  (:use :cl :octets :sensors)
  (:export #:+address+ #:make-turning-target))

(in-package :turning-sensor)

(defconstant +address+ #x68)
(defconstant +name+ #x75)
(defconstant +power+ #x6B)
(defconstant +asleep+ #x40)
(defconstant +first-measured+ #x3B)

(defparameter *lies-still* #(#x00 #xCC #xFF #x34 #x07 #xF0 #xF4 #x20 #x00 #x10 #xFF #xF8 #x01 #x48)
  "At 16 g and 2000 degrees a second: 0.0996 g along X, -0.0996 along Y, 0.9922 along Z, the warmth,
and turns of 0.98, -0.49 and 20 degrees a second.")

(defun fill-registers (registers)
  (fill registers 0)
  (setf (aref registers +name+) +address+)
  (setf (aref registers +power+) +asleep+))

(defun is-awake (registers)
  (not (logbitp 6 (aref registers +power+))))

(defun follow-write (registers place octet)
  "Bit 7 of the power register gives every register its first value."
  (when (and (= place +power+) (logbitp 7 octet))
    (fill-registers registers))

  (if (is-awake registers)
      (replace registers *lies-still* :start1 +first-measured+)
      (fill registers 0 :start +first-measured+ :end (+ +first-measured+ 14))))

(defun make-turning-target ()
  (let ((registers (make-octets 256)))
    (fill-registers registers)
    (make-target :registers registers :after-write #'follow-write)))
