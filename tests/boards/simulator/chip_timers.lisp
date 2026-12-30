;;;; The two timers with their alarms, and the tick generators that drive them.

(defpackage :chip-timers
  (:use :cl :words :core-state :chip-state :chip-parts :chip-clocks)
  (:export #:attach-timers #:find-alarm-time #:round-steps))

(in-package :chip-timers)

(defconstant +alarm-count+ 4)
(defconstant +armed+ #x20)
(defconstant +raised+ #x3C)
(defconstant +enabled+ #x40)
(defconstant +forced+ #x44)

(defstruct timer
  "First-line is the interrupt line of the first alarm. Alarms holds when each is due, or NIL."
  (key :none :type keyword)
  (first-line 0 :type (mod 64))
  (alarms (make-array +alarm-count+ :initial-element nil) :type (simple-vector 4)))

(defun is-paused (chip key)
  (logbitp 0 (held chip key #x30)))

(defun round-steps (steps)
  "The whole steps in a count, which may lie a little below a whole number."
  (values (truncate (+ steps 1d-6))))

(defun check-rate (chip key rate)
  (let ((name (name-device chip key)))
    (when (zerop rate)
      (stop-run "~A is read while its tick generator is off, so it stands still" name))

    (when (> (abs (- rate 1d6)) 1d3)
      (stop-run "~A counts ~A steps in a second in place of a million"
                name (write-fixed rate 0)))))

(defun read-count (chip key)
  "The microseconds that a timer has counted."
  (multiple-value-bind (steps rate) (count-steps chip key (read-seconds chip))
    (unless (is-paused chip key)
      (check-rate chip key rate))

    (round-steps steps)))

;;; Alarms

(defun find-alarm-time (chip key index)
  "When the count comes to the number of an alarm. It compares the lowest 32 bits. The part of a
step since the count is a little below 0 where the count was rounded up."
  (let* ((wanted (held chip key (+ #x10 (* index 4))))
         (count (read-count chip key))
         (left (ldb (byte 32 0) (- wanted count)))
         (now (read-seconds chip))
         (part (- (count-steps chip key now) count)))
    (+ now (/ (- (if (zerop left) (ash 1 32) left) part) 1d6))))

(defun plan-alarm (chip timer index)
  (let ((key (timer-key timer))
        (alarms (timer-alarms timer)))
    (if (and (logbitp index (held chip key +armed+))
             (not (is-paused chip key)))
        (let ((due (find-alarm-time chip key index)))
          (setf (svref alarms index) due)
          (ask-for-time chip due))
        (setf (svref alarms index) nil))))

(defun plan-alarms (chip timer)
  (dotimes (index +alarm-count+)
    (plan-alarm chip timer index)))

(defun drop-alarms (timer mask)
  (dotimes (index +alarm-count+)
    (when (logbitp index mask)
      (setf (svref (timer-alarms timer) index) nil))))

(defun raise-alarm (chip timer index)
  (let ((key (timer-key timer))
        (mask (ash 1 index)))
    (setf (held chip key +armed+) (logandc2 (held chip key +armed+) mask))
    (setf (held chip key +raised+) (logior (held chip key +raised+) mask))
    (setf (svref (timer-alarms timer) index) nil)))

(defun pass-alarms (chip timer now)
  "Raises the alarms that are due, and gives the time of the next one or NIL."
  (let ((soonest nil))
    (dotimes (index +alarm-count+ soonest)
      (let ((due (svref (timer-alarms timer) index)))
        (cond ((null due) nil)
              ((>= now (- due 1d-10)) (raise-alarm chip timer index))
              ((or (null soonest) (< due soonest)) (setf soonest due)))))))

(defun read-raised (chip key)
  (logand (logior (held chip key +raised+) (held chip key +forced+))
          (held chip key +enabled+)))

;;; Registers

(defun pass-waiting (chip)
  "A program that reads the timer again and again and writes nothing only waits. Time runs faster
for it, by 20 microseconds a turn, up to the next event."
  (when (> (incf (chip-turns chip)) 200)
    (let* ((core (chip-core chip))
           (left (- (progress-event (core-progress core)) (core-cycles core)))
           (step (truncate (/ (clock-system-hertz (chip-clock chip)) 50000))))
      (pass-cycles core (max (min step left) 0)))))

(defun read-running-count (chip key)
  (pass-waiting chip)
  (read-count chip key))

(defun read-timer (chip key offset)
  (case offset
    ((#x8 #xC) (stop-run "~A is read through its latch, which an interrupt can spoil"
                         (name-device chip key)))
    (#x24 (ldb (byte 32 32) (read-running-count chip key)))
    (#x28 (ldb (byte 32 0) (read-running-count chip key)))
    (#x48 (read-raised chip key))))

(defun rebase-timer (chip key change)
  "Counts on from the present time after a change of the timer's rate."
  (let* ((now (read-seconds chip))
         (ticks (make-tick-count :steps (count-steps chip key now) :since now))
         (entry (assoc key (clock-ticks (chip-clock chip)))))
    (funcall change)

    (if entry
        (setf (cdr entry) ticks)
        (push (cons key ticks) (clock-ticks (chip-clock chip))))))

(defun change-word (chip key offset old new)
  "Changes a register that sets the rate of a timer, which still counts at the old one before."
  (let ((timer-key (if (eq key :ticks) (find-ticked-timer offset) key)))
    (setf (held chip key offset) old)
    (rebase-timer chip timer-key (lambda ()
                                   (setf (held chip key offset) new)))))

(defun follow-timer (chip timer offset old new value)
  (let ((key (timer-key timer)))
    (case offset
      ((#x10 #x14 #x18 #x1C)
       ;; The others keep their time: one of them may be due at this very moment.
       (let ((index (ash (- offset #x10) -2)))
         (setf (held chip key +armed+) (logior (held chip key +armed+) (ash 1 index)))
         (plan-alarm chip timer index)))
      (#x20
       (setf (held chip key +armed+) (logandc2 old value))
       (drop-alarms timer value))
      (#x30
       (change-word chip key offset old new)
       (plan-alarms chip timer)))))

;;; Tick generators

(defun find-ticked-timer (offset)
  "The timer that a register of the tick generators drives, or NIL."
  (case offset
    ((#x18 #x1C) :timer0)
    ((#x24 #x28) :timer1)))

(defun follow-ticks (chip offset old new)
  (when (find-ticked-timer offset)
    (change-word chip :ticks offset old new)

    (when (and (member offset '(#x1C #x28))
               (logbitp 0 (held chip :ticks (- offset 4)))
               (/= old new))
      (stop-run "~A changes while its generator runs" (name-register chip :ticks offset)))))

(defun attach-timer (chip key first-line)
  (let ((timer (make-timer :key key :first-line first-line)))
    (add-part chip
              (make-part :key key
                         :read (lambda (offset) (read-timer chip key offset))
                         :follow-write (lambda (offset old new value)
                                         (follow-timer chip timer offset old new value))
                         :pass-time (lambda (now) (pass-alarms chip timer now))
                         :read-lines (lambda ()
                                       (ash (ldb (byte 4 0) (read-raised chip key))
                                            first-line))))))

(defun attach-timers (chip)
  (add-part chip
            (make-part :key :ticks
                       :follow-write (lambda (offset old new value)
                                       (declare (ignore value))
                                       (follow-ticks chip offset old new))))
  (attach-timer chip :timer0 0)
  (attach-timer chip :timer1 4))
