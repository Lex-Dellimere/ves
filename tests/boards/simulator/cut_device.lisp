;;;; A device on an I2C bus that was cut off while it sent a byte. It goes on with its bits, one for
;;;; each pulse of the clock, and lets the data line go after a bit that nobody answers or a stop.

(defpackage :cut-device
  (:use :cl :partners)
  (:export #:connect-cut-device))

(in-package :cut-device)

(defstruct device
  "Bits is what it still has to send. Begins-at is when it takes the line, and NIL once it has."
  (data 0 :type fixnum)
  (clock 0 :type fixnum)
  (bits '() :type list)
  (pulses 0 :type fixnum)
  (begins-at nil :type (or null double-float))
  (is-over nil :type boolean)
  (moves-itself nil :type boolean)
  (data-level 1 :type bit)
  (clock-level 1 :type bit))

(defun show-bit (device wires)
  "Pulls the data line for a 0, and leaves it alone for a 1 and for the answer."
  (setf (device-moves-itself device) t)
  (pull-line wires
             (device-data device)
             (and (not (device-is-over device))
                  (eql (first (device-bits device)) 0)))
  (setf (device-moves-itself device) nil))

(defun pass-time (device wires now)
  (let ((begins-at (device-begins-at device)))
    (when (and begins-at (>= now begins-at))
      (setf (device-begins-at device) nil)
      (show-bit device wires))

    (device-begins-at device)))

(defun end-device (device wires reason)
  (setf (device-is-over device) t)
  (add-note wires "the cut device ends after ~D pulses: ~A" (device-pulses device) reason)
  (show-bit device wires))

(defun follow-data (device wires)
  "The data line moves while the clock is high only for a start and a stop."
  (when (= (device-clock-level device) 1)
    (end-device device wires (if (= (device-data-level device) 1) "a stop" "a start"))))

(defun follow-clock (device wires)
  (cond ((= (device-clock-level device) 1)
         (incf (device-pulses device))

         (when (and (null (device-bits device)) (= (device-data-level device) 1))
           (end-device device wires "nobody answers")))
        (t
         (pop (device-bits device))
         (show-bit device wires))))

(defun notice-data (device wires level)
  (unless (= level (device-data-level device))
    (setf (device-data-level device) level)

    (unless (device-moves-itself device)
      (follow-data device wires))))

(defun notice-clock (device wires level)
  (unless (= level (device-clock-level device))
    (setf (device-clock-level device) level)

    (unless (device-moves-itself device)
      (follow-clock device wires))))

(defun notice (device wires pin level)
  (unless (or (device-is-over device) (device-begins-at device))
    (cond ((= pin (device-data device)) (notice-data device wires level))
          ((= pin (device-clock device)) (notice-clock device wires level)))))

(defun connect-cut-device (data clock bits begins-at)
  "A partner on two pins that has these bits still to send, and begins at a time."
  (let ((device (make-device :data data :clock clock :bits bits :begins-at begins-at)))
    (make-partner :pass-time (lambda (wires now) (pass-time device wires now))
                  :notice (lambda (wires pin level) (notice device wires pin level)))))
