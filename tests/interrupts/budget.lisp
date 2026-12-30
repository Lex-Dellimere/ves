;;;; Draws a program again while its timers ask for more than half of the core.

(defpackage :interrupts-budget
  (:use :cl :interrupts-boards)
  (:export #:timer #:make-timer #:find-load #:draw-within-budget))

(in-package :interrupts-budget)

(defparameter *instructions-of-a-beat* 1000
  "About so many the runtime takes for one beat of a timer, beside its reaction.")

(defparameter *most-load* 1/2)

(defparameter *most-draws* 1000)

(defstruct timer
  "The instructions of one run of its reaction, and its period in microseconds."
  work
  period)

(defun find-load (clock timers)
  "The part of the core that the timers take together."
  (loop for timer in timers
        sum (/ (+ (timer-work timer) *instructions-of-a-beat*)
               (count-instructions clock (timer-period timer)))))

(defun draw-within-budget (draw find-load-of)
  "What the function draw gives, drawn again until find-load-of says that it fits."
  (loop repeat *most-draws*
        for drawn = (funcall draw)
        when (<= (funcall find-load-of drawn) *most-load*)
          return drawn
        finally (error "none of ~d programs fits its core" *most-draws*)))
