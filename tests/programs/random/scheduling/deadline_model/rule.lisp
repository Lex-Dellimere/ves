;;;; Draws a set of timers, lines and inputs, and repeats the sum of the rule for each of them.

(defpackage :deadline-model-rule
  (:use :cl :ves-base)
  (:export #:model-line #:line-level #:line-gap #:line-full #:line-short #:line-drops
           #:line-sends
           #:model-timer #:timer-period #:timer-cost #:timer-level #:timer-rank #:timer-ceiling
           #:timer-sends
           #:model-alarm #:alarm-period #:alarm-cost #:alarm-level #:alarm-sends
           #:model-reader #:model-reader-p #:reader-cost #:reader-rank
           #:model-system #:system-lines #:system-timers #:system-alarms #:system-reader
           #:system-clock #:system-idle #:system-pass #:system-base #:system-hold
           #:draw-system #:find-bound #:list-system-parts
           #:*thread* #:*near* #:*clock-late* #:*least-wait*))

(in-package :deadline-model-rule)

(defparameter *thread* 16)

(defparameter *near* 144)

(defparameter *clock-late* 16)

(defparameter *least-wait* 320)

(defparameter *most-window* 3000000)

(defstruct (model-line (:conc-name line-))
  "An interrupt with a gap. The full cost is that of a run, the short one that of a refusal."
  level
  gap
  full
  (short 0)
  drops
  (sends 0))

(defstruct (model-timer (:conc-name timer-))
  "A timer of the thread. Its ceiling is the level up to which it holds the interrupts."
  period
  cost
  (level *thread*)
  rank
  (ceiling *thread*)
  (sends 0))

(defstruct (model-alarm (:conc-name alarm-))
  "A timer above the thread."
  period
  cost
  (level 0)
  (sends 0))

(defstruct (model-reader (:conc-name reader-))
  "The input that hears what the others send."
  cost
  rank)

(defstruct (model-system (:conc-name system-))
  lines
  timers
  alarms
  reader
  clock
  idle
  pass
  base
  hold)

(defstruct costs
  "The least and the most that a piece of code costs."
  chance
  low
  high)

(defun draw-cost (costs)
  (draw-inclusive (costs-chance costs) (costs-low costs) (costs-high costs)))

(defun draw-line (costs)
  (let* ((chance (costs-chance costs))
         (level (draw-inclusive chance 0 5))
         (gap (choose chance '(3000 5000 9000 20000)))
         (full (draw-cost costs))
         (drops (< (draw-fraction chance) 0.3d0)))
    (make-model-line :level level :gap gap :full full :drops drops)))

(defun draw-lines (costs)
  (let* ((chance (costs-chance costs))
         (lines (loop repeat (draw-inclusive chance 0 3)
                      collect (draw-line costs))))
    (dolist (line lines lines)
      (setf (line-short line)
            (draw-inclusive chance (floor (costs-low costs) 2) (line-full line))))))

(defun draw-timer (costs)
  (let* ((chance (costs-chance costs))
         (period (choose chance '(4000 6000 10000 15000 40000)))
         (cost (let* ((plain (draw-cost costs))
                      (times (choose chance '(1 1 5))))
                 (* plain times)))
         (rank (draw-inclusive chance 0 3)))
    (make-model-timer :period period :cost cost :rank rank)))

(defun draw-timers (costs lines)
  (let* ((chance (costs-chance costs))
         (timers (loop repeat (draw-inclusive chance 1 3)
                       collect (draw-timer costs))))
    (dolist (timer timers timers)
      (when (and lines (< (draw-fraction chance) 0.3d0))
        (setf (timer-ceiling timer) (line-level (choose chance lines)))))))

(defun draw-alarm (costs)
  (let* ((period (choose (costs-chance costs) '(5000 8000 16000)))
         (cost (draw-cost costs)))
    (make-model-alarm :period period :cost cost)))

(defun draw-alarms (costs)
  (let* ((chance (costs-chance costs))
         (alarms (loop repeat (choose chance '(0 0 1 2))
                       collect (draw-alarm costs)))
         (levels (choose-some chance '(0 1 2 3 4) 2)))
    (dolist (alarm alarms alarms)
      (setf (alarm-level alarm) (choose chance levels)))))

(defun set-sends (sender count)
  (etypecase sender
    (model-line (setf (line-sends sender) count))
    (model-timer (setf (timer-sends sender) count))
    (model-alarm (setf (alarm-sends sender) count))))

(defun draw-reader (costs senders)
  "In half of the sets one sender sends to an input."
  (let ((chance (costs-chance costs)))
    (when (< (draw-fraction chance) 0.5d0)
      (let* ((cost (draw-cost costs))
             (reader (make-model-reader :cost cost :rank (draw-inclusive chance 0 3))))
        (dolist (sender (choose-some chance senders 1) reader)
          (set-sends sender (draw-inclusive chance 1 3)))))))

(defun draw-system (seed)
  (let* ((chance (make-chance seed))
         (ends (choose chance '((20 200) (50 500))))
         (costs (make-costs :chance chance :low (first ends) :high (second ends)))
         (lines (draw-lines costs))
         (timers (draw-timers costs lines))
         (alarms (draw-alarms costs))
         (reader (draw-reader costs (append timers lines alarms)))
         (clock (draw-cost costs))
         (idle (draw-cost costs))
         (pass (floor (draw-cost costs) 2))
         (base (floor (draw-cost costs) 2))
         (hold (floor (draw-cost costs) 2)))
    (make-model-system :lines lines
                       :timers timers
                       :alarms alarms
                       :reader reader
                       :clock clock
                       :idle idle
                       :pass pass
                       :base base
                       :hold hold)))

(defun list-system-parts (system)
  "All that has a bound."
  (append (system-timers system)
          (system-lines system)
          (system-alarms system)
          (when (system-reader system)
            (list (system-reader system)))))

(defstruct sum
  "One sum of the rule: the window that is tried, and what is planted."
  system
  level
  plant
  latest
  (window 0))

(defun is-planted (sum name)
  (equal (sum-plant sum) name))

(defun count-runs (sum piece)
  (let ((window (sum-window sum)))
    (etypecase piece
      (model-alarm
       (let ((late (if (is-planted sum "late") 0 (+ *clock-late* *least-wait*))))
         (1+ (floor (+ window *near* late) (alarm-period piece)))))
      (model-line (1+ (floor window (line-gap piece))))
      (model-timer (1+ (floor (min window (sum-latest sum)) (timer-period piece)))))))

(defun add-clock (sum)
  (let* ((system (sum-system sum))
         (turned-on (loop for line in (system-lines system)
                          sum (1+ (floor (sum-window sum) (line-gap line)))))
         (runs (+ 1 turned-on (loop for alarm in (system-alarms system)
                                    sum (count-runs sum alarm)))))
    (when (is-planted sum "clock")
      (decf runs))

    (* runs (system-clock system))))

(defun add-handlers (sum)
  "What the lines and the timers above the thread take, up to the level of the sum."
  (let ((system (sum-system sum))
        (level (sum-level sum))
        (entries (if (is-planted sum "entry") 1 2)))
    (+ (loop for line in (system-lines system)
             when (<= (line-level line) level)
               sum (+ (* (count-runs sum line) (line-full line))
                      (* (+ (count-runs sum line) (if (is-planted sum "short") 0 1))
                         (line-short line))))
       (loop for alarm in (system-alarms system)
             when (<= (alarm-level alarm) level)
               sum (* (count-runs sum alarm)
                      (+ (alarm-cost alarm) (* entries (system-base system))))))))

(defun count-sent (sum)
  "The values that the input of the thread may have to read."
  (let ((system (sum-system sum)))
    (+ (loop for timer in (system-timers system)
             sum (* (count-runs sum timer) (timer-sends timer)))
       (loop for line in (system-lines system)
             sum (* (count-runs sum line) (line-sends line)))
       (loop for alarm in (system-alarms system)
             sum (* (count-runs sum alarm) (alarm-sends alarm))))))

(defun add-thread (sum)
  (let* ((system (sum-system sum))
         (reader (system-reader system)))
    (+ (loop for timer in (system-timers system)
             sum (* (count-runs sum timer) (+ (timer-cost timer) (system-pass system))))
       (if reader
           (* (count-sent sum) (reader-cost reader))
           0))))

(defun solve (system level start plant &optional (latest (expt 10 12)))
  "The least window that holds all that can run in it, or NIL."
  (let ((sum (make-sum :system system
                       :level level
                       :plant plant
                       :latest latest
                       :window start)))
    (loop repeat 3000
          do (let ((total (+ start
                             (add-clock sum)
                             (add-handlers sum)
                             (if (= level *thread*) (add-thread sum) 0))))
               (when (<= total (sum-window sum))
                 (return-from solve total))

               (setf (sum-window sum) total)

               (when (> total *most-window*)
                 (return-from solve nil))))

    nil))

(defun find-hold (system level plant)
  "The longest that the interrupts of a level are held."
  (if (equal plant "hold")
      0
      (reduce #'max
              (loop for timer in (system-timers system)
                    when (<= (timer-ceiling timer) level)
                      collect (timer-cost timer))
              :initial-value (max (system-hold system) (system-idle system)))))

(defun list-triggers (system whole)
  "The times within the window at which a timer is due."
  (let ((triggers (make-hash-table)))
    (dolist (timer (system-timers system))
      (loop for turn to (floor whole (timer-period timer))
            do (setf (gethash (* turn (timer-period timer)) triggers) t)))

    (loop for trigger being the hash-keys of triggers
          collect trigger)))

(defun find-thread-bound (system plant)
  (let* ((start (if (equal plant "idle") 0 (system-idle system)))
         (whole (solve system *thread* start plant)))
    (when whole
      (loop for trigger in (if (equal plant "trigger") (list 0) (list-triggers system whole))
            maximize (- (or (solve system *thread* start plant trigger)
                            (error "no window at the trigger ~d" trigger))
                        trigger)))))

(defun find-window (system level plant)
  (solve system level (find-hold system level plant) plant))

(defun find-bound (system piece plant)
  "The longest time from the trigger of the piece to its end, or NIL when there is none."
  (etypecase piece
    ((or model-timer model-reader) (find-thread-bound system plant))
    (model-alarm
     (let ((window (find-window system (alarm-level piece) plant)))
       (when window
         (+ window (if (equal plant "late") 0 (+ *clock-late* *least-wait*))))))
    (model-line
     (let ((window (find-window system (line-level piece) plant)))
       (cond
         ((null window) nil)
         ((line-drops piece) window)
         (t (+ (* 2 window) (line-gap piece) *least-wait* (* 2 *clock-late*))))))))
