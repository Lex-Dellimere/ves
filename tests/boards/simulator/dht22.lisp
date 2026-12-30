;;;; A DHT22 on one line. Its datasheet: the host pulls the line low for 0.8 to 20 ms and lets go.
;;;; The sensor answers with 80 us low and 80 us high, and then with 40 bits, each 50 us low and
;;;; 26 us high for a 0 or 70 us high for a 1. The line rests high behind 50 us low.

(defpackage :dht22
  (:use :cl :partners)
  (:export #:connect-dht22))

(in-package :dht22)

(defparameter *values* '(#x02 #x8C #x81 #x5F)
  "65.2 percent of moisture and 35.1 degrees below zero.")

(defconstant +microsecond+ 1d-6)
(defconstant +shortest-call+ 0.8d-3)
(defconstant +longest-call+ 20d-3)
(defconstant +pause+ 30d-6 "The time from the end of the call to the answer.")

(defstruct sensor
  "Fell-at is when the line last went low. Steps lists the edges of an answer that are still to
come, each as a time and whether the line goes low."
  (pin 0 :type fixnum)
  (fell-at nil :type (or null double-float))
  (steps '() :type list))

(defun list-bits (octets)
  (loop for octet in octets
        append (loop for place from 7 downto 0
                     collect (ldb (byte 1 place) octet))))

(defun list-pulses ()
  "For each pulse of an answer the microseconds that the line is low and then high."
  (let ((sum (ldb (byte 8 0) (reduce #'+ *values*))))
    (append '((80 80))
            (loop for bit in (list-bits (append *values* (list sum)))
                  collect (list 50 (if (= bit 1) 70 26)))
            '((50 0)))))

(defun plan-answer (sensor wires start)
  (setf (sensor-steps sensor)
        (loop with seconds = start
              for (low high) in (list-pulses)
              collect (list seconds t)
              collect (list (+ seconds (* low +microsecond+)) nil)
              do (incf seconds (* (+ low high) +microsecond+))))
  (ask-for-call wires start))

(defun is-call (sensor now)
  "Whether the line was low as long as a host holds it to ask."
  (let ((fell-at (sensor-fell-at sensor)))
    (and fell-at
         (<= +shortest-call+ (- now fell-at) +longest-call+))))

(defun notice (sensor wires pin level)
  "The sensor does not listen while it answers."
  (when (and (= pin (sensor-pin sensor)) (null (sensor-steps sensor)))
    (let ((now (read-time wires)))
      (cond ((= level 0) (setf (sensor-fell-at sensor) now))
            ((is-call sensor now) (plan-answer sensor wires (+ now +pause+)))))))

(defun pass-time (sensor wires now)
  "A step stays in the list while its edge is told, so that the sensor does not hear itself."
  (loop for (seconds is-low) = (first (sensor-steps sensor))
        while (and seconds (>= now seconds))
        do (pull-line wires (sensor-pin sensor) is-low)
           (pop (sensor-steps sensor)))

  (when (sensor-steps sensor)
    (setf (sensor-fell-at sensor) nil))

  (first (first (sensor-steps sensor))))

(defun connect-dht22 (pin)
  (let ((sensor (make-sensor :pin pin)))
    (make-partner :pass-time (lambda (wires now) (pass-time sensor wires now))
                  :notice (lambda (wires pin level) (notice sensor wires pin level)))))
