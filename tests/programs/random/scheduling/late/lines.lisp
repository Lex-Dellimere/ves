;;;; The lines of late programs that work for a while or send the time.

(defpackage :late-lines
  (:use :cl :reactors-lines)
  (:export #:clock #:make-clock #:clock-now #:*millisecond* #:make-work-line #:make-time-line))

(in-package :late-lines)

(defparameter *millisecond* 1000000)

(defstruct clock
  "The time of the model in nanoseconds."
  now)

(defun make-work-line (amount)
  (let ((duration (* amount *millisecond*)))
    (make-statement
     :print (lambda (pad)
              (format nil "~aLinux::wait_until(Linux::time_now() +% ~d)~%" pad duration))
     :work (lambda (pass)
             (incf (clock-now (pass-clock pass)) duration)))))

(defun make-time-line (port)
  "Sends the time in microseconds, cut to the width of a word of 32 bits."
  (make-statement
   :print (lambda (pad)
            (format nil "~asend(~a, wrap(Linux::time_now() / 1000, u32))~%" pad port))
   :work (lambda (pass)
           (send-number pass
                        port
                        (mod (floor (clock-now (pass-clock pass)) 1000) (ash 1 32))))))
