;;;; The pulses that the program puts on its pins.

(defpackage :pulses
  (:use :cl :words :chip-state :chip-pins)
  (:export #:pulse #:pulse-pin #:pulse-hertz #:pulse-share #:find-pulses #:describe-pulse
           #:describe-length
           #:+slice-count+ #:slice #:slice-number #:slice-hertz #:list-slices #:find-share))

(in-package :pulses)

(defconstant +slice-count+ 12)
(defconstant +slice-size+ #x14)

(defstruct slice
  "A pair of pins that counts so many steps in each pulse. Compares holds the steps in which the
even pin is high in its low half, and those of the odd pin in the high half."
  (number 0 :type (mod 12))
  (hertz 0d0 :type double-float)
  (steps 1 :type (integer 1))
  (compares 0 :type word))

(defstruct pulse
  "Share is the part of each pulse in which the pin is high, from 0 to 1."
  (pin 0 :type (mod 30))
  (hertz 0d0 :type double-float)
  (share 0d0 :type double-float))

(defun read-word (chip number offset)
  (held chip :pwm (+ (* number +slice-size+) offset)))

(defun find-divider (chip number)
  (let ((sixteenths (read-word chip number 4)))
    (if (zerop sixteenths)
        256d0
        (/ sixteenths 16d0))))

(defun read-slice (chip number)
  (let ((steps (1+ (read-word chip number 16)))
        (system-hertz (clock-system-hertz (chip-clock chip))))
    (make-slice :number number
                :hertz (/ (/ system-hertz (find-divider chip number)) steps)
                :steps steps
                :compares (read-word chip number 12))))

(defun list-slices (chip)
  "The slices that are on."
  (loop for number from 0 below +slice-count+
        when (logbitp 0 (read-word chip number 0))
          collect (read-slice chip number)))

(defun find-share (slice pin)
  "The part of a pulse in which a pin of the slice is high. The even pins have the same, and the odd
ones."
  (let ((level (ldb (byte 16 (if (oddp pin) 16 0)) (slice-compares slice))))
    (min (/ (coerce level 'double-float) (slice-steps slice)) 1d0)))

(defun is-pin-of (chip slice pin)
  (and (= (read-function chip pin) 4)
       (= (mod (floor pin 2) 8) (slice-number slice))
       (not (logtest (read-pad chip pin) #x180))))

(defun find-pulses-of (chip slice)
  "The pulses of a slice, one for each pin it reaches."
  (loop for pin from 0 below +pin-count+
        when (is-pin-of chip slice pin)
          collect (make-pulse :pin pin
                              :hertz (slice-hertz slice)
                              :share (find-share slice pin))))

(defun find-pulses (chip)
  (loop for slice in (list-slices chip)
        append (find-pulses-of chip slice)))

(defun describe-pulse (pulse)
  (format nil "pin ~D: ~A kHz, high for ~A percent"
          (pulse-pin pulse)
          (write-fixed (/ (pulse-hertz pulse) 1000) 1)
          (write-fixed (* (pulse-share pulse) 100) 1)))

(defun describe-length (pulse)
  "How long the pin is high in each pulse, and how long the pulse is."
  (let ((hertz (pulse-hertz pulse)))
    (format nil "pin ~D: high for ~A us of ~A us"
            (pulse-pin pulse)
            (write-fixed (/ (* (pulse-share pulse) 1d6) hertz) 3)
            (write-fixed (/ 1d6 hertz) 3))))
