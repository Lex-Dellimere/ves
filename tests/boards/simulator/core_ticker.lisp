;;;; SysTick, the counter of the core that falls by one in each cycle.

(defpackage :core-ticker
  (:use :cl :words :core-state)
  (:export #:read-ticker #:take-ticker-flag #:control-ticker #:reload-ticker #:clear-ticker
           #:pass-ticks))

(in-package :core-ticker)

(defun is-running (ticker)
  (logbitp 0 (ticker-control ticker)))

(defun read-ticker (core)
  (let* ((ticker (core-ticker core))
         (gone (- (core-cycles core) (ticker-start ticker)))
         (value (ticker-value ticker))
         (reload (ticker-reload ticker)))
    (cond ((not (is-running ticker)) value)
          ((<= gone value) (- value gone))
          ((zerop reload) 0)
          (t (- reload (mod (- gone value 1) (1+ reload)))))))

(defun find-next-zero (core)
  "The cycles until the counter reaches zero, or NIL when it never does."
  (let ((left (read-ticker core))
        (reload (ticker-reload (core-ticker core))))
    (cond ((plusp left) left)
          ((plusp reload) (1+ reload))
          (t nil))))

(defun plan-ticker (core)
  (let* ((ticker (core-ticker core))
         (left (and (is-running ticker) (find-next-zero core)))
         (next (and left (+ (core-cycles core) left))))
    (setf (ticker-next ticker) next)

    (when next
      (ask-for-event core next))))

(defun take-ticker-flag (core)
  "Whether the counter has passed zero since the last question."
  (shiftf (ticker-flag (core-ticker core)) 0))

(defun control-ticker (core value)
  (let ((ticker (core-ticker core)))
    (setf (ticker-value ticker) (read-ticker core))
    (setf (ticker-start ticker) (core-cycles core))
    (setf (ticker-control ticker) (ldb (byte 3 0) value))
    (plan-ticker core)))

(defun reload-ticker (core value)
  (setf (ticker-reload (core-ticker core)) (ldb (byte 24 0) value))
  (plan-ticker core))

(defun clear-ticker (core)
  (let ((ticker (core-ticker core)))
    (setf (ticker-value ticker) 0)
    (setf (ticker-start ticker) (core-cycles core))
    (setf (ticker-flag ticker) 0)
    (plan-ticker core)))

(defun start-next-round (ticker now)
  "Moves the start of the counter to its last zero, and the next zero behind the present cycle."
  (let ((round (1+ (ticker-reload ticker)))
        (next (ticker-next ticker)))
    (setf (ticker-value ticker) 0)

    (if (= round 1)
        (setf (ticker-start ticker) now
              (ticker-next ticker) nil)
        (let ((passed (floor (- now next) round)))
          (setf (ticker-start ticker) (+ next (* passed round)))
          (setf (ticker-next ticker) (+ next (* (1+ passed) round)))))))

(defun pass-ticks (core)
  (let* ((ticker (core-ticker core))
         (next (ticker-next ticker))
         (now (core-cycles core)))
    (when (and next (>= now next))
      (setf (ticker-flag ticker) 1)

      (when (logbitp 1 (ticker-control ticker))
        (pushnew 15 (exceptions-pending (core-exceptions core))))

      (start-next-round ticker now))))
