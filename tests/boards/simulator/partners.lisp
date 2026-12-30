;;;; Devices outside a board that follow its pins and pull them low, as those on a bus do.

(defpackage :partners
  (:use :cl :words)
  (:export #:wires #:make-wires #:pull-line #:add-note #:read-time #:ask-for-call
           #:partner #:make-partner #:pass-time-of-partners #:tell-partners))

(in-package :partners)

(defstruct wires
  "What a partner gets from its board. Pull takes a pin and whether it goes low, and note a text.
Read-time gives the seconds since the start. Ask-for-call takes a time at which the board passes the
time again."
  (pull nil :type function)
  (note nil :type function)
  (read-time nil :type function)
  (ask-for-call nil :type function))

(defun pull-line (wires pin is-low)
  "Pulls a pin low, or lets it go."
  (funcall (wires-pull wires) pin is-low))

(defun add-note (wires control &rest arguments)
  (funcall (wires-note wires) (apply #'format nil control arguments)))

(defun read-time (wires)
  (funcall (wires-read-time wires)))

(defun ask-for-call (wires seconds)
  (funcall (wires-ask-for-call wires) seconds))

(defun pass-no-time (wires now)
  (declare (ignore wires now))
  nil)

(defstruct partner
  "Pass-time takes the wires and the present time, and gives when it is due again or NIL. Notice
takes the wires, a pin and the level that the pin has got."
  (pass-time #'pass-no-time :type function)
  (notice nil :type function))

(defun pass-time-of-partners (partners wires now)
  "Lets each partner do what is due, and gives the time of the next event or NIL."
  (find-earliest (loop for partner in partners
                       collect (funcall (partner-pass-time partner) wires now))))

(defun tell-partners (partners wires pin level)
  (dolist (partner partners)
    (funcall (partner-notice partner) wires pin level)))
