;;;; The model of the core: what a program logs when lines interrupt as the reference says.

(defpackage :levels-model
  (:use :cl :word-model :boards :levels-program :levels-text)
  (:export #:make-core #:run-core #:core-deepest #:core-asked #:core-printed-count #:core-full
           #:count-all-faults #:model-gap))

(in-package :levels-model)

(defparameter *ring-places* 16)

(defparameter *thread-level* 100
  "Less urgent than every interrupt.")

(defparameter *most-printed* 3000)

(defparameter *most-turns* 5000)

(defparameter *spare-number* 99
  "A raised input stands behind every line of its level.")

(define-condition model-end (error)
  ((reason :initarg :reason :reader model-end-reason))
  (:documentation "The run stops: the reason is :long or :policy."))

(define-condition model-gap (error) ()
  (:documentation "The program misses a reaction that the run needs, as after a cut."))

(defstruct ring
  (items '())
  (new '())
  is-cut
  lost)

(defstruct (core (:constructor make-bare-core))
  "Rooms are conses of the key of a ring and its places. The pending lines are their names, and
printed holds the lines last first."
  plan
  board-lines
  rooms
  (states (make-hash-table))
  (rings (make-hash-table :test #'equal))
  (handlers (make-hash-table :test #'equal))
  (spares (make-hash-table))
  (faults (make-hash-table))
  (pending '())
  (level 100)
  (shared 0)
  (asked 0)
  (nested 0)
  (deepest 0)
  (full 0)
  (printed '())
  (printed-count 0))

(defstruct frame
  "One run of a reaction, with the rings that it has sent to."
  reaction
  state
  (value 0)
  (sent '()))

;; The timer of the reactor Ending has no number, so each input with a number is more urgent than
;; an interrupt of another reactor.
(defun mark-raised (core)
  "An input with a level runs at that level."
  (dolist (reaction (list-reactions (core-plan core)))
    (let ((level (reaction-level reaction)))
      (when (and (eq (reaction-trigger reaction) :input) level)
        (setf (reaction-raised reaction) t)
        (setf (gethash level (core-spares core))
              (append (gethash level (core-spares core)) (list reaction)))))))

(defun make-core (plan board-lines &optional rooms)
  (let ((core (make-bare-core :plan plan :board-lines board-lines :rooms rooms)))
    (dolist (reactor (plan-reactors plan))
      (setf (gethash reactor (core-states core)) (copy-alist (reactor-states reactor))))

    (dolist (link (plan-links plan))
      (setf (gethash (cons (link-target link) (link-input link)) (core-rings core)) (make-ring)))

    (dolist (reaction (plan-raws plan))
      (setf (gethash (reaction-detail reaction) (core-handlers core)) reaction))

    (dolist (reaction (list-reactions plan))
      (when (eq (reaction-trigger reaction) :interrupt)
        (setf (gethash (reaction-detail reaction) (core-handlers core)) reaction)))

    (mark-raised core)

    core))

(defun say (core text)
  (push text (core-printed core))

  (when (> (incf (core-printed-count core)) *most-printed*)
    (error 'model-end :reason :long)))

(defun count-all-faults (core)
  (loop for count being the hash-values of (core-faults core)
        sum count))

(defun find-ceiling (reactor)
  "The level at which the reactions of a reactor run."
  (reduce #'min
          (loop for reaction in (reactor-reactions reactor)
                when (or (eq (reaction-trigger reaction) :interrupt) (reaction-raised reaction))
                  collect (reaction-level reaction))
          :initial-value *thread-level*))

(defun find-handler (core line)
  (or (gethash line (core-handlers core))
      (error 'model-gap)))

(defun find-ring (core reaction)
  (gethash (cons (reactor-name (reaction-owner reaction)) (reaction-detail reaction))
           (core-rings core)))

(defun discard-pending (core line)
  (setf (core-pending core) (remove line (core-pending core) :test #'equal)))

(defun list-waiting (core)
  "What waits and may run now, each as its level, its number and its line, which spares lack."
  (append
   (loop for line in (core-pending core)
         for level = (reaction-level (find-handler core line))
         when (< level (core-level core))
           collect (list level (cdr (assoc line (core-board-lines core) :test #'string=)) line))
   (loop for level being the hash-keys of (core-spares core) using (hash-value readers)
         when (and (< level (core-level core))
                   (some (lambda (reader) (ring-items (find-ring core reader))) readers))
           collect (list level *spare-number* nil))))

(defun find-most-urgent (entries)
  (reduce (lambda (best entry)
            (if (or (< (first entry) (first best))
                    (and (= (first entry) (first best)) (< (second entry) (second best))))
                entry
                best))
          entries))

(defun send-to-ring (core frame link value)
  "Puts a value into the ring of an input, or does what its overrun says."
  (let* ((key (cons (link-target link) (link-input link)))
         (ring (gethash key (core-rings core)))
         (reader (or (find (link-input link)
                           (reactor-reactions (find-reactor (core-plan core) (link-target link)))
                           :key #'reaction-detail
                           :test #'equal)
                     (error 'model-gap)))
         (count (+ (if (ring-is-cut ring) 1 (length (ring-items ring))) (length (ring-new ring))))
         (room (or (cdr (assoc key (core-rooms core) :test #'equal)) *ring-places*)))
    (pushnew ring (frame-sent frame))
    (when (>= count room)
      (incf (core-full core)))

    (cond
      ((< count room)
       (setf (ring-new ring) (append (ring-new ring) (list value))))
      ((equal (reaction-overrun reader) "latest")
       (setf (ring-new ring) (list value))
       (setf (ring-is-cut ring) t))
      ((equal (reaction-overrun reader) "fault")
       (setf (ring-lost ring) t)))))

(defun send-value (core frame port value)
  (let ((name (reactor-name (reaction-owner (frame-reaction frame)))))
    (dolist (link (plan-links (core-plan core)))
      (when (and (string= (link-source link) name) (string= (link-output link) port))
        (send-to-ring core frame link value)))))

(defun work-out (expression state value)
  (ecase (first expression)
    (:value value)
    (:state (cdr (assoc (second expression) state :test #'string=)))
    (:number (second expression))
    (:do (destructuring-bind (sign left right) (rest expression)
           (cut-number (apply-operator sign
                                       (work-out left state value)
                                       (work-out right state value))
                       "u32")))))

(defun work-out-in (frame expression)
  (work-out expression (frame-state frame) (frame-value frame)))

(defun store (frame name value)
  (setf (cdr (assoc name (frame-state frame) :test #'string=)) value))

(defun run-send (core frame line)
  (let ((number (work-out-in frame (send-line-value line)))
        (times (send-line-times line)))
    (loop for step from 1 to times
          do (send-value core frame (send-line-port line)
                         (mod (+ number (if (= times 1) 0 step)) *word*)))))

(defun run-send-until (core frame line)
  (let ((number (work-out-in frame (send-line-value line))))
    (loop for step from 1 to (send-line-times line)
          do (cond ((/= step (send-line-leaves line))
                    (send-value core frame (send-line-port line) (mod (+ number step) *word*)))
                   ((zerop (mod number (send-line-divisor line)))
                    (throw 'left-early nil))))))

(defun run-divide (frame line)
  (let ((left-over (mod (work-out-in frame (divide-line-value line)) (divide-line-divisor line))))
    (when (zerop left-over)
      (throw 'check-failed nil))

    (store frame (divide-line-name line) (floor 1000 left-over))))

(defun run-climb (core frame line)
  (let ((height (1+ (mod (work-out-in frame (climb-line-value line)) (climb-line-divisor line)))))
    (when (> height *deepest-climb*)
      (throw 'check-failed nil))

    (say core (format nil "height ~d" height))))

(defun holds (frame value divisor remainder)
  (= (mod (work-out-in frame value) divisor) remainder))

(defun walk-line (core frame line)
  (etypecase line
    (set-line (store frame (set-line-name line) (work-out-in frame (set-line-value line))))
    (send-line (if (send-line-leaves line)
                   (run-send-until core frame line)
                   (run-send core frame line)))
    (leave-line (when (holds frame
                             (leave-line-value line)
                             (leave-line-divisor line)
                             (leave-line-remainder line))
                  (throw 'left-early nil)))
    (pend-line (ask-line core (pend-line-line line)))
    (share-line (setf (core-shared core)
                      (mod (+ (core-shared core) (work-out-in frame (share-line-value line)))
                           *word*)))
    (divide-line (run-divide frame line))
    (climb-line (run-climb core frame line))
    (say-line (say core (format nil "says ~d" (work-out-in frame (say-line-value line)))))
    (when-line (walk-lines core
                           frame
                           (if (holds frame
                                      (when-line-value line)
                                      (when-line-divisor line)
                                      (when-line-remainder line))
                               (when-line-yes line)
                               (when-line-no line))))))

(defun walk-lines (core frame lines)
  (dolist (line lines)
    (walk-line core frame line)))

(defun ask-line (core line)
  (when (<= (incf (core-asked core)) *most-asked*)
    (pushnew line (core-pending core) :test #'string=)
    (take-waiting core)))

(defun commit-sends (frame)
  "What a reaction sent arrives when it ends well."
  (dolist (ring (frame-sent frame))
    (let ((kept (if (ring-is-cut ring)
                    (subseq (ring-items ring) 0 (min 1 (length (ring-items ring))))
                    (ring-items ring))))
      (setf (ring-items ring) (append kept (ring-new ring)))
      (setf (ring-new ring) '())
      (setf (ring-is-cut ring) nil))))

(defun take-value (core reaction)
  "An input that has run takes its value out of the ring."
  (when (eq (reaction-trigger reaction) :input)
    (let ((ring (find-ring core reaction)))
      (unless (ring-items ring)
        (error "the ring of an input is empty"))

      (pop (ring-items ring)))))

(defun check-lost (core reaction)
  (when (and (eq (reaction-trigger reaction) :input)
             (equal (reaction-overrun reaction) "fault")
             (ring-lost (find-ring core reaction)))
    (setf (ring-lost (find-ring core reaction)) nil)
    (throw 'check-failed nil)))

(defun say-states (core frame)
  (loop for (name . value) in (frame-state frame)
        do (say core (format nil "  ~a ~d" (subseq name 0 (min 4 (length name))) value))))

(defun try-reaction (core frame)
  "False when a check fails."
  (let ((reaction (frame-reaction frame)))
    (catch 'check-failed
      (check-lost core reaction)
      (say core (print-title reaction))

      (catch 'left-early
        (walk-lines core frame (reaction-lines reaction))
        (say-states core frame))

      (when (and (equal (reaction-overrun reaction) "fault")
                 (member (reaction-detail reaction) (core-pending core) :test #'equal))
        (throw 'check-failed nil))

      (commit-sends frame)
      t)))

(defun put-state-back (core reactor before)
  "The count keeps what the reaction gave it, and every other state what it had."
  (let ((after (gethash reactor (core-states core))))
    (setf (gethash reactor (core-states core))
          (loop for (name . value) in before
                collect (cons name (if (string= name "count")
                                       (cdr (assoc name after :test #'string=))
                                       value))))))

(defun recover (core frame before)
  "What a failed check does: the state goes back, and the reactor starts again."
  (let* ((reaction (frame-reaction frame))
         (reactor (reaction-owner reaction)))
    (say core "a check failed")
    (put-state-back core reactor before)

    (dolist (ring (frame-sent frame))
      (setf (ring-new ring) '())
      (setf (ring-is-cut ring) nil))

    (dolist (other (reactor-reactions reactor))
      (when (eq (reaction-trigger other) :interrupt)
        (discard-pending core (reaction-detail other))))

    (take-value core reaction)
    (when (> (incf (gethash reactor (core-faults core) 0)) *most-faults*)
      (error 'model-end :reason :policy))

    (dolist (other (reactor-reactions reactor))
      (when (eq (reaction-trigger other) :start)
        (react core other 0)))))

(defun react (core reaction value)
  (let* ((state (gethash (reaction-owner reaction) (core-states core)))
         (before (copy-alist state))
         (frame (make-frame :reaction reaction :state state :value value)))
    (if (try-reaction core frame)
        (take-value core reaction)
        (recover core frame before))))

(defun run-guarded (core reaction value)
  (let ((before (core-level core)))
    (setf (core-level core) (min before (find-ceiling (reaction-owner reaction))))
    (react core reaction value)
    (setf (core-level core) before)

    (take-waiting core)))

(defun read-input (core reaction)
  (let ((ring (find-ring core reaction)))
    (when (equal (reaction-overrun reaction) "latest")
      (setf (ring-items ring) (last (ring-items ring))))

    (run-guarded core reaction (first (ring-items ring)))))

(defun read-urgent (core readers)
  (loop for reader = (find-if (lambda (reaction) (ring-items (find-ring core reaction))) readers)
        while reader
        do (read-input core reader)))

(defun enter-line (core reaction)
  (if (eq (reaction-trigger reaction) :raw)
      (progn
        (say core (print-title reaction))
        (walk-lines core (make-frame :reaction reaction) (reaction-lines reaction)))
      (run-guarded core reaction 0))

  (when (equal (reaction-overrun reaction) "drop")
    (discard-pending core (reaction-detail reaction))))

(defun run-waiting (core level line)
  "Runs the line at its level, or without a line the raised inputs of the level."
  (let ((before (core-level core)))
    (cond (line
           (discard-pending core line)
           (setf (core-level core) level)
           (setf (core-deepest core) (max (core-deepest core) (incf (core-nested core))))
           (enter-line core (find-handler core line))
           (decf (core-nested core)))
          (t
           (setf (core-level core) level)
           (read-urgent core (gethash level (core-spares core)))))

    (setf (core-level core) before)))

(defun take-waiting (core)
  (loop for entries = (list-waiting core)
        while entries
        do (destructuring-bind (level number line) (find-most-urgent entries)
             (declare (ignore number))
             (run-waiting core level line))))

(defun run-first-ready (core ranked due time)
  "Runs the first reaction of the thread that has work, and says whether one had."
  (dolist (reaction ranked)
    (when (and (eq (reaction-trigger reaction) :input) (ring-items (find-ring core reaction)))
      (read-input core reaction)
      (return t))

    (when (and (eq (reaction-trigger reaction) :every) (<= (gethash reaction due) time))
      (incf (gethash reaction due) (reaction-detail reaction))
      (run-guarded core reaction 0)
      (return t))))

(defun run-clock (core ranked due)
  "The thread until the last round of the reactor that ends the program."
  (let ((time 0)
        (ending 0))
    (loop repeat *most-turns*
          do (unless (run-first-ready core ranked due time)
               (cond ((< ending time)
                      (incf ending)
                      (when (= ending (plan-rounds (core-plan core)))
                        (say core (format nil "shared ~d" (core-shared core)))
                        (return-from run-clock)))
                     (t
                      (setf time (reduce #'min
                                         (loop for next being the hash-values of due
                                               collect next)
                                         :initial-value (1+ ending)))))))

    (error 'model-end :reason :long)))

(defun find-rank (reaction)
  (if (or (null (reaction-level reaction)) (eq (reaction-trigger reaction) :every))
      256
      (reaction-level reaction)))

(defun run-rounds (core)
  (let ((reactions (list-reactions (core-plan core)))
        (due (make-hash-table)))
    ;; The first starts run below every level, so nothing interrupts them.
    (setf (core-level core) -1)
    (dolist (reaction reactions)
      (when (eq (reaction-trigger reaction) :start)
        (react core reaction 0)))

    (setf (core-level core) *thread-level*)
    (take-waiting core)

    (dolist (reaction reactions)
      (when (eq (reaction-trigger reaction) :every)
        (setf (gethash reaction due) (reaction-detail reaction))))

    (run-clock core
               (stable-sort (remove-if #'reaction-raised reactions) #'< :key #'find-rank)
               due)))

(defun run-core (core)
  "The lines that the program prints and its exit code, or NIL when it runs too long."
  (handler-case (progn
                  (run-rounds core)
                  (values (reverse (core-printed core)) 0))
    (model-end (end)
      (if (eq (model-end-reason end) :long)
          nil
          (values (reverse (core-printed core)) 1)))))
