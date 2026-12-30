;;;; Runs the reactions of a program in logical time, as the compiled program has to.

(defpackage :reactors-model
  (:use :cl :reactors-parts :reactors-lines)
  (:export #:course #:course-printed #:course-exit-code #:course-fault-count
           #:world #:make-first-world #:world-printed-count #:end-course #:count-fault
           #:list-reactions #:rank-reactions #:is-log-reaction #:print-received #:take-input
           #:find-state #:copy-state #:restore-state #:deliver
           #:run-network))

(in-package :reactors-model)

(defparameter *fault-limit* 2)

(defparameter *least-urgent* 1000)

(defparameter *most-steps* 20000)

(defstruct course
  "What a program prints, its exit code and its faults."
  printed
  exit-code
  fault-count)

(defstruct world
  network
  ;; The table of each reactor's states, by its name.
  (states (make-hash-table :test #'equal))
  ;; The values that wait at an input, oldest first, by the names of reactor and input.
  (queues (make-hash-table :test #'equal))
  (faults (make-hash-table :test #'equal))
  ;; Newest first.
  (printed '())
  (printed-count 0))

(defun make-state-table (reactor)
  (let ((state (make-hash-table :test #'equal)))
    (loop for (name . value) in (reactor-states reactor)
          do (setf (gethash name state) value))

    state))

(defun make-first-world (network)
  (let ((world (make-world :network network)))
    (dolist (reactor (network-order network))
      (setf (gethash (reactor-name reactor) (world-states world)) (make-state-table reactor)))

    world))

(defun end-course (world exit-code)
  (make-course :printed (reverse (world-printed world))
               :exit-code exit-code
               :fault-count (loop for count being the hash-values of (world-faults world)
                                  sum count)))

(defun count-fault (world name)
  (incf (gethash name (world-faults world) 0)))

(defun list-reactions (network)
  (loop for reactor in (network-order network)
        append (reactor-reactions reactor)))

(defun find-urgency (reaction)
  (or (reaction-priority reaction) *least-urgent*))

(defun rank-reactions (reactions)
  "The most urgent first, and of equal ones the one that stands first."
  (stable-sort (copy-list reactions) #'< :key #'find-urgency))

(defun find-state (world reaction)
  (gethash (reactor-name (reaction-reactor reaction)) (world-states world)))

(defun copy-state (state)
  (let ((copy (make-hash-table :test #'equal)))
    (loop for name being the hash-keys of state using (hash-value value)
          do (setf (gethash name copy) value))

    copy))

(defun restore-state (state before)
  "What a fault leaves of the states: all as before but the kept ones."
  (loop for name being the hash-keys of before using (hash-value value)
        unless (is-kept name)
          do (setf (gethash name state) value)))

(defun is-log-reaction (world reaction)
  (eq (reaction-reactor reaction) (network-log (world-network world))))

(defun print-received (world reaction value)
  (let ((inputs (reactor-inputs (network-log (world-network world)))))
    (push (format nil "~d ~d " (position (reaction-detail reaction) inputs :test #'string=) value)
          (world-printed world))
    (incf (world-printed-count world))))

(defun find-queue-key (reaction)
  (cons (reactor-name (reaction-reactor reaction)) (reaction-detail reaction)))

(defun take-input (world reaction)
  "The value that the reaction gets next, or nil. With latest the older ones are dropped."
  (let* ((key (find-queue-key reaction))
         (queue (gethash key (world-queues world))))
    (when queue
      (when (equal (reaction-overrun reaction) "latest")
        (setf queue (last queue)))

      (setf (gethash key (world-queues world)) (rest queue))
      (first queue))))

(defun deliver (world pass)
  "Puts what a reaction sent into the queues of all inputs that its ports are wired to."
  (loop for (port . number) in (reverse (pass-sent pass))
        do (dolist (wire (network-wires (world-network world)))
             (when (and (string= (wire-source wire) (pass-reactor pass))
                        (string= (wire-port wire) port))
               (let ((key (cons (wire-target wire) (wire-input wire))))
                 (setf (gethash key (world-queues world))
                       (append (gethash key (world-queues world)) (list number))))))))

(defun find-start (reactor)
  (find :start (reactor-reactions reactor) :key #'reaction-trigger))

(defun react (world reaction &optional value)
  (if (is-log-reaction world reaction)
      (print-received world reaction value)
      (run-reaction world reaction value)))

(defun restart-reactor (world reaction before)
  "A fault puts the states back and runs on start again, until one fault is too many."
  (let ((reactor (reaction-reactor reaction)))
    (restore-state (find-state world reaction) before)

    (when (> (count-fault world (reactor-name reactor)) *fault-limit*)
      (error 'reactor-fault))

    (let ((start (find-start reactor)))
      (when start
        (react world start)))))

(defun run-reaction (world reaction value)
  "What the reaction sends goes out only when it ends without a fault."
  (let* ((state (find-state world reaction))
         (before (copy-state state))
         (pass (make-pass :reactor (reactor-name (reaction-reactor reaction))
                          :state state
                          :value value)))
    (handler-case (run-statements (reaction-lines reaction) pass)
      (reactor-fault ()
        (restart-reactor world reaction before)
        (return-from run-reaction)))

    (deliver world pass)))

(defun run-ready (world reaction time due)
  "Runs the reaction if it is ready, and says whether it was."
  (case (reaction-trigger reaction)
    (:input
     (let ((value (take-input world reaction)))
       (when value
         (react world reaction value)
         t)))
    (:every
     (when (<= (gethash reaction due) time)
       (incf (gethash reaction due) (reaction-detail reaction))
       (react world reaction)
       t))))

(defun make-due-table (reactions)
  "The time at which each timer is due next."
  (let ((due (make-hash-table :test #'eq)))
    (dolist (reaction reactions)
      (when (eq (reaction-trigger reaction) :every)
        (setf (gethash reaction due) (reaction-detail reaction))))

    due))

(defun go-round (world)
  "True when the log has all its values, nil when the program takes too long."
  (let* ((reactions (list-reactions (world-network world)))
         (ranked (rank-reactions reactions))
         (due (make-due-table reactions))
         (time 0))
    (dolist (reaction reactions)
      (when (eq (reaction-trigger reaction) :start)
        (react world reaction)))

    (loop repeat *most-steps*
          do (when (>= (world-printed-count world) (network-value-count (world-network world)))
               (return t))

             (unless (some (lambda (reaction) (run-ready world reaction time due)) ranked)
               (when (zerop (hash-table-count due))
                 (return nil))

               (setf time (loop for next being the hash-values of due
                                minimize next))))))

(defun run-network (network)
  "The course of the program, or nil when it takes too long."
  (let ((world (make-first-world network)))
    (handler-case (when (go-round world)
                    (end-course world 0))
      (reactor-fault ()
        (end-course world 1)))))
