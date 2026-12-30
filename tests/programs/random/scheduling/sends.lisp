;;;; Random reactors that send in loops and leave by ret or by a fault, against a model.

(defpackage :sends
  (:use :cl :ves-base/seeded-random :more-random :routines :sends-body)
  (:import-from :steps #:statement-lines)
  (:export #:*targets* #:write-program))

(in-package :sends)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxRISCV32" "LinuxRISCV64"))

(defparameter *most-faults* 1000)

(defstruct input
  reactor
  name
  port)

(defstruct plan
  "The type of each port, the inputs that read them and the bodies of the two reactions."
  types
  inputs
  source-body
  middle-body)

(defun find-type (types port)
  (cdr (assoc port types :test #'string=)))

(defun draw-port-types (source)
  (loop for port in '("away" "aside" "onward")
        collect (cons port (port-type-name (choose source *port-types*)))))

(defun draw-inputs (source)
  (let* ((has-straight (is-chosen source 0.5d0))
         (has-beside (is-chosen source 0.6d0)))
    (append (list (make-input :reactor "Middle" :name "given" :port "away")
                  (make-input :reactor "Sink" :name "came" :port "onward"))
            (when has-straight
              (list (make-input :reactor "Sink" :name "straight" :port "away")))
            (when has-beside
              (list (make-input :reactor "Sink" :name "beside" :port "aside"))))))

(defun list-source-ports (types inputs)
  "The ports of the first reactor that some input reads, each with its type."
  (loop for port in '("away" "aside")
        when (find port inputs :key #'input-port :test #'string=)
          collect (assoc port types :test #'string=)))

(defun write-middle-body (source types may-fault source-sent)
  (let ((rules (make-rules :ports (list (assoc "onward" types :test #'string=))
                           :may-fault (and may-fault (is-chosen source 0.5d0))
                           :most-sent (floor *most-sent* (max 1 source-sent)))))
    (write-body source rules '("sum" "turn_now" "value_now"))))

(defun draw-plan (source proof)
  (let* ((types (draw-port-types source))
         (may-fault (and (string= proof "Flow") (is-chosen source 0.7d0)))
         (inputs (draw-inputs source))
         (rules (make-rules :ports (list-source-ports types inputs)
                            :may-fault may-fault
                            :most-sent *most-sent*)))
    (multiple-value-bind (body sent) (write-body source rules '("sum" "turn_now"))
      (make-plan :types types
                 :inputs inputs
                 :source-body body
                 :middle-body (write-middle-body source types may-fault sent)))))

(defun print-reactor (name lines)
  (format nil "reactor ~a {~%~a~%}~%~%" name (indent-lines lines 1)))

(defun print-source (plan)
  (print-reactor
   "Source"
   (append (loop for (port . type) in (list-source-ports (plan-types plan) (plan-inputs plan))
                 collect (format nil "output ~a: ~a" port type))
           (list "" "var turn: Turns = 0" "var sum: u32 = 5" "" "on every 1ms {"
                 "    when turn {"
                 (format nil "        ~d -> Linux::exit(0)" *turn-count*)
                 "        _ -> none"
                 "    }"
                 ""
                 "    turn = turn +% 1"
                 "    turn_now = turn"
                 (indent-lines (statement-lines (plan-source-body plan)) 1)
                 "    sum = sum +% (turn_now ^ 1)"
                 "}"))))

(defun print-middle (plan)
  (let ((away (find-type (plan-types plan) "away"))
        (onward (find-type (plan-types plan) "onward")))
    (print-reactor
     "Middle"
     (list (format nil "input given: ~a" away)
           (format nil "output onward: ~a" onward)
           "" "var turn: Turns = 0" "var sum: u32 = 9" "" "on input given(value) {"
           "    turn = turn +% 1"
           "    turn_now = turn"
           (format nil "    value_now: u32 = ~a" (port-type-received (find-port-type away)))
           (indent-lines (statement-lines (plan-middle-body plan)) 1)
           "    sum = sum +% (turn_now ^ value_now)"
           "}"))))

(defun print-logging (input types)
  "The reaction of the sink that logs what comes in at an input."
  (let ((type (find-port-type (find-type types (input-port input)))))
    (list ""
          (format nil "on input ~a(value) {" (input-name input))
          (format nil "    number: u32 = ~a" (port-type-received type))
          (format nil "    Log::info(\"~a {number}\")" (input-name input))
          "}")))

(defun print-sink (plan)
  (let ((inputs (remove "Middle" (plan-inputs plan) :key #'input-reactor :test #'string=))
        (types (plan-types plan)))
    (print-reactor
     "Sink"
     (append (loop for input in inputs
                   collect (format nil "input ~a: ~a"
                                   (input-name input) (find-type types (input-port input))))
             (loop for input in inputs
                   append (print-logging input types))))))

(defun print-connections (plan)
  (format nil "~{~a~}"
          (loop for input in (plan-inputs plan)
                collect (format nil "connect ~a.~a -> ~a.~a~%"
                                (if (string= (input-port input) "onward") "Middle" "Source")
                                (input-port input)
                                (input-reactor input)
                                (input-name input)))))

(defun print-text (plan)
  (let ((reactors (concatenate 'string
                               (print-source plan)
                               (print-middle plan)
                               (print-sink plan))))
    (concatenate 'string (print-helpers reactors) reactors (print-connections plan))))

(defstruct reactor
  "The sum of the source or the middle reactor, and how often its reaction ran."
  body
  sum
  (turn 0))

(defstruct queue
  (items (make-array 16 :adjustable t :fill-pointer 0))
  (taken 0))

(defstruct model
  "The queue at each input in the order of the inputs, and the lines of the log, the newest first."
  queues
  (lines '()))

(defun has-items (queue)
  (< (queue-taken queue) (length (queue-items queue))))

(defun take-item (queue)
  (prog1 (aref (queue-items queue) (queue-taken queue))
    (incf (queue-taken queue))))

(defun start-run (reactor value)
  (let ((state (make-run-state)))
    (write-number state "sum" (reactor-sum reactor))
    (write-number state "turn_now" (reactor-turn reactor))
    (write-number state "value_now" value)

    state))

(defun keep-sum (reactor state ending value)
  "A run that reaches its end adds its turn and its value to the sum."
  (let ((sum (read-number state "sum")))
    (when (eq ending :finished)
      (setf sum (cut-word (+ sum (logxor (reactor-turn reactor) (or value 1))))))

    (setf (reactor-sum reactor) sum)))

(defun react (reactor &optional value)
  "Runs the reaction once. Gives what it sends in order, or :faulted."
  (incf (reactor-turn reactor))

  (let* ((state (start-run reactor value))
         (ending (run-body (reactor-body reactor) state)))
    (cond
      ((eq ending :faulted) :faulted)
      (t (keep-sum reactor state ending value)
         (reverse (run-state-sent state))))))

(defun deliver (model sent)
  "Puts each value in the queue of each input that reads its port."
  (if (eq sent :faulted)
      (push "fault" (model-lines model))
      (loop for (port . value) in sent
            do (loop for (input . queue) in (model-queues model)
                     when (string= (input-port input) port)
                       do (vector-push-extend value (queue-items queue))))))

(defun run-waiting (model middle)
  "Takes the waiting values one by one, always from the first input that has one."
  (loop for (input . queue) = (find-if #'has-items (model-queues model) :key #'cdr)
        while input
        do (let ((value (take-item queue)))
             (if (string= (input-reactor input) "Middle")
                 (deliver model (react middle value))
                 (push (format nil "~a ~d" (input-name input) value) (model-lines model))))))

(defun list-wanted-lines (plan)
  (let ((source (make-reactor :body (plan-source-body plan) :sum 5))
        (middle (make-reactor :body (plan-middle-body plan) :sum 9))
        (model (make-model :queues (loop for input in (plan-inputs plan)
                                         collect (cons input (make-queue))))))
    (loop repeat *turn-count*
          do (deliver model (react source))
             (run-waiting model middle))

    (reverse (model-lines model))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "sends ~d" seed)))
         (proof (choose-one-of source "Flow" "Errors"))
         (plan (draw-plan source proof)))
    (make-program :text (print-text plan)
                  :wanted (list-wanted-lines plan)
                  :proof proof
                  :most-faults *most-faults*
                  :target (aref *targets* (mod seed (length *targets*))))))
