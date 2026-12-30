;;;; The stages in which a program ends: it is asked to, then killed, then nobody waits any longer.

(defpackage :ves-base/timing
  (:use :cl)
  (:export #:timing #:make-timing #:timing-stage #:timing-has-run-out #:add-seconds #:is-past
           #:set-stage #:start-quiet-limit #:is-limit-over #:is-quiet-limit-over #:find-wait))

(in-package :ves-base/timing)

(defstruct timing
  "The stage is :running, :asked or :killed. It ends at the limit, or earlier at the quiet limit if
no output comes. Both are moments, or NIL."
  (stage :running)
  limit
  quiet-limit
  has-run-out)

(defun read-moment ()
  "The seconds of a clock that never goes back."
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun add-seconds (seconds)
  "The moment so many seconds from here, or NIL for NIL."
  (and seconds (+ (read-moment) (rational seconds))))

(defun is-past (moment)
  (and moment (>= (read-moment) moment)))

(defun set-stage (timing stage seconds)
  (setf (timing-stage timing) stage)
  (setf (timing-limit timing) (add-seconds seconds))
  (setf (timing-quiet-limit timing) nil))

(defun start-quiet-limit (timing seconds)
  (setf (timing-quiet-limit timing) (add-seconds seconds)))

(defun is-limit-over (timing)
  (is-past (timing-limit timing)))

(defun is-quiet-limit-over (timing)
  (is-past (timing-quiet-limit timing)))

(defun find-wait (timing longest)
  "The milliseconds until the next limit or the moment longest, or -1 if there is none."
  (let ((moments (remove nil (list (timing-limit timing) (timing-quiet-limit timing) longest))))
    (if moments
        (max 0 (ceiling (* 1000 (- (reduce #'min moments) (read-moment)))))
        -1)))
