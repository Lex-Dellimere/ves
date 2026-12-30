;;;; An MPU-6050 that sleeps until a program wakes it, as a device with registers on I2C.

(defpackage :machine-motion-sensor
  (:use :cl :machine-board)
  (:export #:make-motion-sensor #:push-sensor #:lean-sensor))

(in-package :machine-motion-sensor)

(defconstant +power+ #x6B)
(defconstant +identity+ #x75)
(defconstant +push-range+ #x1C)
(defconstant +first-measurement+ #x3B)
(defconstant +restart+ #x80)
(defconstant +asleep+ #x40)
(defconstant +awake+ 1)
(defconstant +widest+ #x18)
(defconstant +steps+ 2048 "For each g, in a range of 16 g.")

(defun forget-all (registers identity)
  (fill registers 0)
  (setf (aref registers +power+) +asleep+
        (aref registers +identity+) identity))

(defun make-motion-sensor (&key (identity #x68))
  (let ((sensor (make-target
                 :after-write (lambda (registers place octet)
                                (when (and (= place +power+) (= octet +restart+))
                                  (forget-all registers identity))))))
    (forget-all (target-registers sensor) identity)
    sensor))

(defun is-measuring (registers)
  (and (= (aref registers +power+) +awake+)
       (= (aref registers +push-range+) +widest+)))

(defun keep-word (registers place value)
  (let ((bits (ldb (byte 16 0) (round (* value +steps+)))))
    (setf (aref registers place) (ash bits -8)
          (aref registers (1+ place)) (logand bits #xFF))))

(defun push-sensor (sensor push)
  "push is what lies along X, Y and Z, in g. A sensor that sleeps keeps its zeros."
  (let ((registers (target-registers sensor)))
    (when (is-measuring registers)
      (loop for part in push
            for place from +first-measurement+ by 2
            do (keep-word registers place part)))))

(defun lean-sensor (sensor degrees)
  "The sensor lies on a table that leans to the front."
  (let ((angle (* degrees (/ pi 180))))
    (push-sensor sensor (list (- (sin angle)) 0 (cos angle)))))
