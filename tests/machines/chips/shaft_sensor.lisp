;;;; An AS5047P. It answers each order of 16 bits while the next one comes in.

(defpackage :machine-shaft-sensor
  (:use :cl)
  (:export #:shaft-sensor #:make-shaft-sensor #:shaft-sensor-is-cut #:shaft-sensor-shaft
           #:begin-word #:trade-word-octet))

(in-package :machine-shaft-sensor)

(defconstant +ask-angle+ #xFFFF)
(defconstant +ask-errors+ #x4001)
(defconstant +error-mark+ #x4000)

(defstruct shaft-sensor
  "shaft is the angle in turns. order holds the bytes of the present order, and has-error stays
until somebody reads the errors."
  (shaft 0d0)
  (order '())
  (answer 0)
  (has-error nil)
  (is-cut nil))

(defun make-word (sensor data)
  "The highest bit makes the count of ones even."
  (let ((word (logior data (if (shaft-sensor-has-error sensor) +error-mark+ 0))))
    (if (oddp (logcount word))
        (logior word #x8000)
        word)))

(defun find-steps (sensor)
  (mod (floor (* (shaft-sensor-shaft sensor) 16384)) 16384))

(defun follow-order (sensor word)
  "Gives the data that the next answer holds."
  (cond
    ((= word +ask-angle+)
     (find-steps sensor))
    ((= word +ask-errors+)
     (setf (shaft-sensor-has-error sensor) nil)
     0)
    (t
     (setf (shaft-sensor-has-error sensor) t)
     0)))

(defun begin-word (sensor)
  (setf (shaft-sensor-order sensor) '()))

(defun trade-word-octet (sensor octet)
  "Gives what the sensor sends back while it hears a byte. A cut wire reads as ones."
  (let* ((is-first (null (shaft-sensor-order sensor)))
         (said (ldb (byte 8 (if is-first 8 0)) (shaft-sensor-answer sensor))))
    (push octet (shaft-sensor-order sensor))

    (unless is-first
      (destructuring-bind (low high) (shaft-sensor-order sensor)
        (let ((data (follow-order sensor (logior (ash high 8) low))))
          (setf (shaft-sensor-answer sensor) (make-word sensor data)))))

    (if (shaft-sensor-is-cut sensor) #xFF said)))
