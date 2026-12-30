;;;; A core that runs the schedule, the levels, the gaps and the clock, at hostile moments.

(defpackage :deadline-model-core
  (:use :cl :ves-base :deadline-model-rule)
  (:export #:run-core #:find-worst))

(in-package :deadline-model-core)

(defstruct (live-line (:conc-name live-))
  "A line as it runs."
  line
  (due 0)
  is-off
  is-pending
  (asked 0)
  is-active
  next
  style)

(defstruct (live-timer (:conc-name live-timer-))
  "A timer or an alarm with the time at which it is due."
  piece
  due)

(defstruct job
  "A job that runs or waits to run again. Its work is a function that gives how long it works and
the function that goes on from there, or NIL twice when it is done."
  level
  work
  (left 0)
  (wake 0)
  line)

(defstruct core
  system
  chance
  lines
  timers
  alarms
  (now 0)
  (logical 0)
  (stack '())
  (mask (list 17))
  (sent '())
  (target 1000000000)
  is-clock-waiting
  (asked-levels '())
  (worst (make-hash-table)))

(defun find-worst (core piece)
  "The longest time that the piece took from its trigger."
  (gethash piece (core-worst core) 0))

(defun draw-up-to (core first last)
  (draw-inclusive (core-chance core) first last))

(defun pick (core &rest choices)
  (choose (core-chance core) choices))

(defun note (core piece since)
  (setf (gethash piece (core-worst core))
        (max (find-worst core piece) (- (core-now core) since))))

(defun arm (core time least)
  (setf (core-target core) (min (core-target core) (max time (+ (core-now core) least)))))

(defun send-values (core count)
  (setf (core-sent core)
        (append (core-sent core)
                (make-list count :initial-element (core-now core)))))

(defun meet (core moment)
  "Lets everything come together shortly around one moment."
  (flet ((draw-near (most)
           (+ moment (draw-up-to core -20 most))))
    (dolist (state (core-lines core))
      (let* ((due (draw-near (pick core 5 300 900)))
             (next (draw-near 5)))
        (setf (live-due state) due
              (live-next state) next
              (live-style state) "always")))

    (dolist (state (core-alarms core))
      (setf (live-timer-due state) (draw-near (pick core 5 300 900))))))

(defun look (core)
  "Asks for the alarms that are due, and arms the clock for the others."
  (dolist (state (core-alarms core))
    (if (<= (live-timer-due state) (+ (core-now core) *near*))
        (pushnew (alarm-level (live-timer-piece state)) (core-asked-levels core))
        (arm core
             (+ (live-timer-due state) (draw-up-to core 0 (+ *clock-late* *least-wait*)))
             0))))

(defun end-job ()
  (values nil nil))

(defun end-gaps (core)
  "Turns the lines on again whose gap is over."
  (dolist (state (core-lines core))
    (when (and (live-is-off state) (<= (live-due state) (core-now core)))
      (setf (live-is-off state) nil)

      (when (line-drops (live-line state))
        (setf (live-is-pending state) nil))))

  (dolist (state (core-lines core))
    (when (live-is-off state)
      (arm core (live-due state) *least-wait*))))

(defun run-clock (core)
  (let* ((cost (system-clock (core-system core)))
         (early (draw-up-to core 0 cost)))
    (values early
            (lambda ()
              (end-gaps core)
              (look core)

              (values (- cost early) #'end-job)))))

(defun take-interrupt (core state asked early)
  (let ((line (live-line state)))
    (setf (live-due state) (+ (core-now core) (line-gap line)))

    (values (- (line-full line) early)
            (lambda ()
              (send-values core (line-sends line))
              (note core line asked)

              (when (line-drops line)
                (setf (live-is-pending state) nil))

              (end-job)))))

(defun refuse-interrupt (core state asked early)
  "An interrupt that comes too soon turns its line off."
  (setf (live-is-off state) t)

  (unless (live-is-pending state)
    (setf (live-is-pending state) t
          (live-asked state) asked))

  (setf (live-asked state) (min (live-asked state) asked))
  (arm core (live-due state) *least-wait*)

  (values (- (line-short (live-line state)) early) #'end-job))

(defun run-interrupt (core state)
  (setf (live-is-pending state) nil)

  (let* ((asked (live-asked state))
         (line (live-line state))
         (early (draw-up-to core 0 (min (line-short line) (line-full line)))))
    (values early
            (lambda ()
              (if (>= (core-now core) (live-due state))
                  (take-interrupt core state asked early)
                  (refuse-interrupt core state asked early))))))

(defun find-due-alarm (core level)
  (find-if (lambda (state)
             (and (= (alarm-level (live-timer-piece state)) level)
                  (<= (live-timer-due state) (+ (core-now core) *near*))))
           (core-alarms core)))

(defun run-alarms (core level)
  "Runs each alarm of the level that is due, and then looks at the others."
  (let ((state (find-due-alarm core level)))
    (if state
        (let* ((alarm (live-timer-piece state))
               (since (live-timer-due state))
               (early (draw-up-to core 0 (alarm-cost alarm))))
          (values early
                  (lambda ()
                    (incf (live-timer-due state) (alarm-period alarm))

                    (values (- (alarm-cost alarm) early)
                            (lambda ()
                              (send-values core (alarm-sends alarm))
                              (note core alarm since)
                              (run-alarms core level))))))
        (values (system-base (core-system core))
                (lambda ()
                  (look core)
                  (end-job))))))

(defun hold (core level cost after)
  "Works with the interrupts from this level on held."
  (push (min level (first (core-mask core))) (core-mask core))

  (values cost
          (lambda ()
            (pop (core-mask core))
            (funcall after))))

(defun find-ready-timer (core)
  "The timer that the schedule takes next, or the reader, or NIL."
  (let ((best nil)
        (best-rank nil))
    (dolist (state (core-timers core))
      (let ((rank (timer-rank (live-timer-piece state))))
        (when (and (<= (live-timer-due state) (core-logical core))
                   (or (null best) (< rank best-rank)))
          (setf best state
                best-rank rank))))

    (let ((reader (system-reader (core-system core))))
      (if (and (core-sent core) (or (null best) (< (reader-rank reader) best-rank)))
          reader
          best))))

(defun read-value (core)
  (let ((since (pop (core-sent core)))
        (reader (system-reader (core-system core))))
    (values (reader-cost reader)
            (lambda ()
              (note core reader since)
              (run-thread core)))))

(defun run-timer (core state)
  (let* ((timer (live-timer-piece state))
         (since (live-timer-due state))
         (after (lambda ()
                  (send-values core (timer-sends timer))
                  (note core timer since)
                  (run-thread core))))
    (incf (live-timer-due state) (timer-period timer))

    (if (< (timer-ceiling timer) *thread*)
        (hold core (timer-ceiling timer) (timer-cost timer) after)
        (values (timer-cost timer) after))))

(defun rest-idle (core)
  "The end of a sleep, half of the time with all interrupts held."
  (let ((idle (system-idle (core-system core)))
        (after (lambda () (run-thread core))))
    (if (< (draw-fraction (core-chance core)) 0.5d0)
        (hold core -1 idle after)
        (values idle after))))

(defun wait-for-timer (core)
  (let ((first (loop for state in (core-timers core)
                     minimize (live-timer-due state))))
    (if (<= first (core-now core))
        (progn
          (setf (core-logical core) first)

          (values (system-pass (core-system core))
                  (lambda () (run-thread core))))
        (progn
          (arm core first 0)

          (values (cons :sleep first)
                  (lambda () (rest-idle core)))))))

(defun run-thread (core)
  "The schedule up to the next time it works."
  (let ((ready (find-ready-timer core)))
    (cond
      ((null ready) (wait-for-timer core))
      ((model-reader-p ready) (read-value core))
      (t (run-timer core ready)))))

(defun draw-wait (core state)
  "The time to the next interrupt of a line. Each way is drawn each time."
  (let* ((gap (line-gap (live-line state)))
         (random-wait (draw-up-to core 1 (* 3 gap)))
         (gap-wait (+ gap (draw-up-to core -60 60)))
         (late-wait (pick core (floor (* gap 9) 10) 60 60 (* 2 gap)))
         (style (live-style state)))
    (cond
      ((string= style "always") 37)
      ((string= style "random") random-wait)
      ((string= style "gap") gap-wait)
      (t late-wait))))

(defun pull (core)
  "Lets the lines and the clock ask for their interrupts."
  (dolist (state (core-lines core))
    (when (<= (live-next state) (core-now core))
      (unless (live-is-pending state)
        (setf (live-is-pending state) t
              (live-asked state) (core-now core)))

      (setf (live-next state) (+ (core-now core) (max (draw-wait core state) 1)))))

  (when (<= (core-target core) (core-now core))
    (setf (core-target core) 1000000000
          (core-is-clock-waiting core) t)))

(defun find-most-urgent (core)
  "A list of the level, the place and what asks: the clock, a line or a level of alarms."
  (let ((found (when (core-is-clock-waiting core)
                 (list (list 0 -1 :clock)))))
    (loop for state in (core-lines core)
          for index from 0
          when (and (live-is-pending state)
                    (not (live-is-off state))
                    (not (live-is-active state)))
            do (push (list (line-level (live-line state)) index state) found))

    (dolist (level (core-asked-levels core))
      (push (list level (+ 50 level) level) found))

    (first (sort found (lambda (one other)
                         (or (< (first one) (first other))
                             (and (= (first one) (first other))
                                  (< (second one) (second other)))))))))

(defun start-job (core level asker)
  (cond
    ((eq asker :clock)
     (setf (core-is-clock-waiting core) nil)
     (make-job :level level :work (lambda () (run-clock core))))
    ((integerp asker)
     (setf (core-asked-levels core) (remove asker (core-asked-levels core)))
     (make-job :level level :work (lambda () (run-alarms core asker))))
    (t
     (setf (live-is-active asker) t)
     (make-job :level level :work (lambda () (run-interrupt core asker)) :line asker))))

(defun resume-job (core job)
  "Runs the code of the job up to where it works again, or ends it."
  (multiple-value-bind (amount work) (funcall (job-work job))
    (cond
      ((null work)
       (pop (core-stack core))
       (when (job-line job)
         (setf (live-is-active (job-line job)) nil)))
      (t
       (setf (job-work job) work)
       (if (consp amount)
           (setf (job-left job) -1
                 (job-wake job) (cdr amount))
           (setf (job-left job) amount))))))

(defun find-next-trigger (core)
  "The next time something outside changes."
  (reduce #'min (mapcar #'live-next (core-lines core)) :initial-value (core-target core)))

(defun pass-time (core job)
  "Lets the job work, or the core sleep, up to the next trigger."
  (let ((coming (find-next-trigger core)))
    (cond
      ((= (job-left job) -1)
       (if (or (core-sent core) (>= (core-now core) (job-wake job)))
           (setf (job-left job) 0)
           (setf (core-now core) (max (core-now core) (min coming (job-wake job))))))
      (t
       (let ((worked (min (job-left job) (max (- coming (core-now core)) 0))))
         (when (zerop worked)
           (setf worked (min (job-left job) 1)))

         (incf (core-now core) worked)
         (decf (job-left job) worked))))))

(defun step-core (core)
  (pull core)

  (let ((found (find-most-urgent core))
        (top (first (core-stack core))))
    (cond
      ((and found
            (< (first found) (job-level top))
            (< (first found) (first (core-mask core))))
       (push (start-job core (first found) (third found)) (core-stack core)))
      ((zerop (job-left top)) (resume-job core top))
      (t (pass-time core top)))))

(defun start-lines (core)
  (dolist (state (core-lines core))
    (setf (live-next state) (draw-up-to core 0 20000))
    (setf (live-style state) (pick core "always" "random" "gap" "late"))))

(defun make-started-core (system seed)
  (let* ((chance (make-chance seed))
         (start (draw-inclusive chance 0 3000))
         (core (make-core
                :system system
                :chance chance
                :logical start
                :lines (mapcar (lambda (line) (make-live-line :line line)) (system-lines system))
                :timers (mapcar (lambda (timer)
                                  (make-live-timer :piece timer
                                                   :due (+ start (timer-period timer))))
                                (system-timers system))
                :alarms (mapcar (lambda (alarm)
                                  (make-live-timer :piece alarm
                                                   :due (+ start (alarm-period alarm))))
                                (system-alarms system)))))
    (start-lines core)

    (when (< (draw-fraction chance) 0.7d0)
      (meet core (+ start (timer-period (choose chance (system-timers system))))))

    (look core)

    core))

(defun run-core (system seed end)
  "Runs one core of the system up to the time of the end, and gives it."
  (let ((core (make-started-core system seed)))
    (setf (core-stack core)
          (list (make-job :level *thread* :work (lambda () (run-thread core)))))

    (loop while (< (core-now core) end)
          do (step-core core))

    core))
