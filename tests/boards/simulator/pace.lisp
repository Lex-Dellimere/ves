;;;; Holds a simulation back when it runs ahead of the clock of this computer.

(defpackage :pace
  (:use :cl)
  (:export #:pace #:begin-pace #:keep-pace))

(in-package :pace)

(defconstant +margin+ 0.001d0)

(defstruct pace
  "The time on the board and on this computer at the same moment, in seconds."
  (board-seconds 0d0 :type double-float)
  (seconds-here 0d0 :type double-float))

(defun read-time-here ()
  (/ (coerce (get-internal-real-time) 'double-float) internal-time-units-per-second))

(defun begin-pace (board-seconds)
  (make-pace :board-seconds board-seconds :seconds-here (read-time-here)))

(defun keep-pace (pace board-seconds)
  "Sleeps until this computer is as far as the board."
  (let ((ahead (- (- board-seconds (pace-board-seconds pace))
                  (- (read-time-here) (pace-seconds-here pace)))))
    (when (> ahead +margin+)
      (sleep ahead))))
