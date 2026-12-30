;;;; Runs late programs on a clock that moves only when the program works or waits.

(defpackage :late-model
  (:use :cl :reactors-parts :reactors-lines :reactors-model :late-lines)
  (:export #:run-late-network #:*first-time* #:*late-fault-limit* #:*window-milliseconds*))

(in-package :late-model)

;; Shortly before the low word of the time is full.
(defparameter *first-time* (- (ash 1 32) (* 30 *millisecond*)))

(defparameter *late-fault-limit* 3)

(defparameter *window-milliseconds* 40)

(defparameter *most-steps* 20000)

(defstruct schedule
  "The logical time is that of the reaction that runs, and begun that at which the timers start."
  world
  (clock (make-clock :now *first-time*))
  (logical *first-time*)
  (begun *first-time*)
  has-begun
  ;; When each timer is due next.
  (due (make-hash-table :test #'eq))
  (timers '())
  ;; The times of each reactor's faults, newest first.
  (fault-times (make-hash-table :test #'equal)))

(defun find-now (schedule)
  (clock-now (schedule-clock schedule)))

(defun find-due (schedule timer)
  (gethash timer (schedule-due schedule)))

(defun find-period (timer)
  (* (reaction-detail timer) *millisecond*))

(defun is-strict (reaction)
  "Whether a timer faults when its next turn has come in the meantime."
  (and (eq (reaction-trigger reaction) :every)
       (equal (reaction-overrun reaction) "fault")))

(defun skip-missed (schedule timer overrun)
  "With drop the turns that have come are left out, and with latest the newest of them stays."
  (let ((period (find-period timer))
        (due (find-due schedule timer))
        (now (find-now schedule)))
    (when (<= due now)
      (let ((newest (+ due (* (floor (- now due) period) period))))
        (setf (gethash timer (schedule-due schedule))
              (if (string= overrun "drop")
                  (+ newest period)
                  newest))))))

(defun record-fault (schedule name)
  "Signals the fault on when it is one too many within the window."
  (let ((time (- (schedule-logical schedule) (schedule-begun schedule)))
        (recent (gethash name (schedule-fault-times schedule))))
    (when (and (>= (length recent) *late-fault-limit*)
               (< (- time (nth (1- *late-fault-limit*) recent))
                  (* *window-milliseconds* *millisecond*)))
      (error 'reactor-fault))

    (push time (gethash name (schedule-fault-times schedule)))))

(defun drop-strict-turns (schedule reactor)
  (dolist (timer (schedule-timers schedule))
    (when (and (eq (reaction-reactor timer) reactor) (is-strict timer))
      (skip-missed schedule timer "drop"))))

(defun react (schedule reaction &optional value)
  (let ((world (schedule-world schedule)))
    (if (is-log-reaction world reaction)
        (print-received world reaction value)
        (run-reaction schedule reaction value))))

(defun restart-reactor (schedule reaction before)
  "A restart drops the turns that the timers with fault have missed."
  (let ((world (schedule-world schedule))
        (reactor (reaction-reactor reaction)))
    (restore-state (find-state world reaction) before)
    (count-fault world (reactor-name reactor))
    (record-fault schedule (reactor-name reactor))

    (dolist (start (reactor-reactions reactor))
      (when (eq (reaction-trigger start) :start)
        (react schedule start)))

    (when (and (schedule-has-begun schedule) (not (eq (reaction-trigger reaction) :start)))
      (drop-strict-turns schedule reactor))))

(defun check-deadline (schedule reaction)
  (when (and (is-strict reaction)
             (<= (find-due schedule reaction) (find-now schedule)))
    (error 'reactor-fault)))

(defun run-reaction (schedule reaction value)
  (let* ((world (schedule-world schedule))
         (state (find-state world reaction))
         (before (copy-state state))
         (pass (make-pass :reactor (reactor-name (reaction-reactor reaction))
                          :state state
                          :value value
                          :clock (schedule-clock schedule))))
    (handler-case (progn
                    (run-statements (reaction-lines reaction) pass)
                    (check-deadline schedule reaction))
      (reactor-fault ()
        (restart-reactor schedule reaction before)
        (return-from run-reaction)))

    (deliver world pass)))

(defun run-timer (schedule timer)
  "After a run, a timer with drop or latest skips the turns that have come in the meantime."
  (incf (gethash timer (schedule-due schedule)) (find-period timer))
  (react schedule timer)

  (when (member (reaction-overrun timer) '("drop" "latest") :test #'equal)
    (skip-missed schedule timer (reaction-overrun timer))))

(defun run-ready (schedule reaction)
  "Runs the reaction if it is ready, and says whether it was."
  (case (reaction-trigger reaction)
    (:input
     (let ((value (take-input (schedule-world schedule) reaction)))
       (when value
         (react schedule reaction value)
         t)))
    (:every
     (when (<= (find-due schedule reaction) (schedule-logical schedule))
       (run-timer schedule reaction)
       t))))

(defun begin-timers (schedule reactions)
  "The reactions on start run, and then the timers count from the time at which they end."
  (dolist (reaction reactions)
    (when (eq (reaction-trigger reaction) :start)
      (react schedule reaction)))

  (setf (schedule-logical schedule) (find-now schedule))
  (setf (schedule-begun schedule) (find-now schedule))
  (setf (schedule-has-begun schedule) t)

  (dolist (timer (schedule-timers schedule))
    (setf (gethash timer (schedule-due schedule))
          (+ (find-now schedule) (find-period timer)))))

(defun wait-for-timer (schedule)
  "Moves the time to the first timer that is due, unless it has passed."
  (let ((first-due (loop for due being the hash-values of (schedule-due schedule)
                         minimize due)))
    (setf (clock-now (schedule-clock schedule)) (max (find-now schedule) first-due))
    (setf (schedule-logical schedule) first-due)))

(defun go-through (schedule network)
  "True when the log has all its values, nil when the program takes too long."
  (let* ((world (schedule-world schedule))
         (reactions (list-reactions network))
         (ranked (rank-reactions reactions)))
    (setf (schedule-timers schedule)
          (remove-if-not (lambda (reaction) (eq (reaction-trigger reaction) :every)) reactions))
    (begin-timers schedule reactions)

    (loop repeat *most-steps*
          do (when (>= (world-printed-count world) (network-value-count network))
               (return t))

             (unless (some (lambda (reaction) (run-ready schedule reaction)) ranked)
               (when (zerop (hash-table-count (schedule-due schedule)))
                 (return nil))

               (wait-for-timer schedule)))))

(defun run-late-network (network)
  "The course of the program, or nil when it takes too long."
  (let ((world (make-first-world network)))
    (handler-case (when (go-through (make-schedule :world world) network)
                    (end-course world 0))
      (reactor-fault ()
        (end-course world 1)))))
