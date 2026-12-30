;;;; Runs a whole program of the model: its tables, its first reactor and its second one.

(in-package :expressions-model)

;; What a program has to print, and how it has to end, for some arguments.
(defstruct model-run
  arguments
  output
  code
  faults
  ;; Why the last fault came, or NIL.
  fault)

(defun sample-argument (source kind)
  (let* ((low (kind-low kind))
         (high (kind-high kind))
         (edges (list low high 0 1 (floor high 2) (1+ low) 2 7))
         (value (if (< (draw-fraction source) 0.5d0)
                    (choose source edges)
                    (draw-inclusive source low high))))
    (if (< (draw-fraction source) 0.3d0)
        (mod value 50)
        value)))

(defun sample-arguments (draft number)
  (let ((source (make-chance number)))
    (loop for (nil . kind) in (draft-arguments draft)
          collect (sample-argument source kind))))

(defun work-out-tables (draft)
  "The values outside every function. One whose line the reducer dropped is missing."
  (let ((fixed (make-names)))
    (loop for (name . value) across (draft-tables draft)
          for holder = (find-if (lambda (item)
                                  (member value (node-parts item)))
                                (draft-items draft))
          unless (and holder (node-is-dropped holder))
            do (setf (gethash name fixed) (run-node value (make-state fixed))))

    fixed))

(defun list-messages (draft state)
  (let ((messages (draft-messages draft)))
    (loop for index from 0 to (messages-count messages)
          collect (apply-to state (messages-source messages) (messages-name messages) index))))

(defun run-first-reactor (draft state)
  "The messages for the second reactor, or :fault and why when a fault ends the first one."
  (handler-case
      (progn
        (dolist (line (draft-body draft))
          (run-node line state))

        (if (draft-second-reactor draft)
            (list-messages draft state)
            '()))
    (model-fault (fault) (values :fault (fault-reason fault)))))

(defun take-message (second-reactor state message)
  "A fault puts the state of the reactor back, and gives why. NIL without one."
  (let ((before (copy-names (state-names state))))
    (set-name state (second-reactor-bound second-reactor) message)
    (setf (state-depth state) 0)

    (handler-case
        (progn
          (dolist (line (second-reactor-lines second-reactor))
            (run-node line state))

          nil)
      (model-fault (fault)
        (setf (state-names state) before)

        (fault-reason fault)))))

(defun make-second-state (second-reactor first-state)
  (let ((state (make-state (state-fixed first-state) (state-printed first-state))))
    (setf (state-steps state) (state-steps first-state))

    (loop for (name nil first-value) in (second-reactor-states second-reactor)
          do (set-name state name (run-node first-value state)))

    state))

(defun run-second-reactor (draft first-state messages)
  "The count of faults and why the last came. Each drops its message, and one more than the limit
ends the program."
  (let* ((second-reactor (draft-second-reactor draft))
         (state (make-second-state second-reactor first-state))
         (faults 0)
         (last-reason nil))
    (dolist (message messages)
      (let ((reason (take-message second-reactor state message)))
        (when reason
          (setf last-reason reason)

          (when (> (incf faults) *fault-limit*)
            (return-from run-second-reactor (values faults last-reason))))))

    (format (state-printed state) "~d " (1+ faults))

    (values faults last-reason)))

(defun make-faulted-run (arguments printed reason)
  "A fault in the first reactor starts it again, up to the limit."
  (let ((starts (1+ *fault-limit*)))
    (make-model-run :arguments arguments
                    :output (format nil "~v@{~a~:*~}" starts printed)
                    :code 1
                    :faults starts
                    :fault reason)))

(defun make-finished-run (arguments state faults reason)
  (make-model-run :arguments arguments
                  :output (get-output-stream-string (state-printed state))
                  :code (if (> faults *fault-limit*) 1 0)
                  :faults faults
                  :fault reason))

(defun run-draft (draft arguments)
  (let ((state (make-state (work-out-tables draft))))
    (loop for (name) in (draft-arguments draft)
          for value in arguments
          do (set-name state name value))

    (multiple-value-bind (messages reason) (run-first-reactor draft state)
      (cond
        ((eq messages :fault)
         (make-faulted-run arguments (get-output-stream-string (state-printed state)) reason))
        ((draft-second-reactor draft)
         (multiple-value-bind (faults last-reason) (run-second-reactor draft state messages)
           (make-finished-run arguments state faults last-reason)))
        (t (make-finished-run arguments state 0 nil))))))
