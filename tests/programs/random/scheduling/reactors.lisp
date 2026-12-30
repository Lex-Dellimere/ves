;;;; Random programs of several reactors, checked against a model of the schedule.

(defpackage :reactors
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :reactors-parts
        :reactors-lines)
  (:import-from :reactors-print #:print-network)
  (:import-from :reactors-model
                #:run-network #:course-printed #:course-exit-code #:course-fault-count)
  (:export #:write-program #:write-network #:make-habits #:make-network-program))

(in-package :reactors)

(defparameter *word* (ash 1 32))

(defparameter *urgencies* '(nil nil 0 1 2 3 5 9))

(defparameter *overruns* '(nil nil nil "latest" "drop" "fault"))

(defstruct habits
  "What a kind of program adds to the lines of a reaction and to a reactor that is full."
  (add-lines (lambda (source statements)
               (declare (ignore source))
               statements))
  (finish-reactor (lambda (source reactor)
                    (declare (ignore source reactor)))))

(defstruct writer
  source
  habits
  (reactors '())
  (wires '())
  log)

(defun choose-first-number (source)
  (let* ((narrow (draw-below source 100))
         (wide (draw-below source *word*)))
    (choose source (list 0 1 narrow wide))))

(defun choose-states (source)
  "Numbers of their own, and by chance a kept count, a kept pair and a list."
  (append (loop for name in (choose-some source
                                         '("one" "two" "three")
                                         (draw-inclusive source 1 3))
                collect (cons name (choose-first-number source)))
          (when (is-chosen source 0.4d0)
            (list (cons "count" (draw-below source *word*))))
          (when (is-chosen source 0.3d0)
            (let* ((first-number (draw-below source *word*))
                   (second-number (draw-below source *word*)))
              (list (cons "pair.first" first-number) (cons "pair.second" second-number))))
          (when (is-chosen source 0.4d0)
            (loop for place below 3
                  collect (cons (format nil "list[~d]" place) (draw-below source 100))))))

(defun choose-outputs (source)
  "Up to two ports, and one that goes to the log."
  (append (loop for number below (draw-inclusive source 0 2)
                collect (format nil "~a~d" (choose source '("port" "wide")) number))
          (list "notes")))

(defun write-reactor (source index)
  (make-reactor :name (format nil "Part~d" index)
                :states (choose-states source)
                :has-ghost (is-chosen source 0.25d0)
                :outputs (choose-outputs source)))

(defun add-wire (writer reactor port target input)
  (setf (reactor-inputs target) (append (reactor-inputs target) (list input)))
  (setf (writer-wires writer)
        (append (writer-wires writer)
                (list (make-wire :source (reactor-name reactor)
                                 :port port
                                 :target (reactor-name target)
                                 :input input)))))

(defun connect-port (writer reactor index port later)
  "Wires a port to one or two of the reactors behind it, and drops a port that has none."
  (let ((source (writer-source writer)))
    (cond
      ((string= port "notes")
       (add-wire writer reactor port (writer-log writer) (format nil "from~d" index)))
      ((null later)
       (setf (reactor-outputs reactor)
             (remove port (reactor-outputs reactor) :test #'string= :count 1)))
      (t
       (dolist (target (choose-some source
                                    later
                                    (draw-inclusive source 1 (min 2 (length later)))))
         (add-wire writer reactor port target (format nil "in~d_~a" index port)))))))

(defun connect-reactors (writer)
  "Values only go to later reactors, so nothing comes back in the same instant."
  (loop for (reactor . later) on (writer-reactors writer)
        for index from 0
        do (dolist (port (reactor-outputs reactor))
             (connect-port writer reactor index port later))))

(defun choose-leaf (source reactor has-value)
  (cond
    ((and has-value (is-chosen source 0.4d0))
     (make-value-term))
    ((is-chosen source 0.7d0)
     (make-state-term (choose source (list-state-names reactor))))
    (t
     (let ((wide (draw-below source *word*)))
       (make-number-term (choose source (list 1 2 3 7 31 255 wide)))))))

(defun choose-term (source reactor has-value &optional (depth 2))
  (let ((roll (draw-fraction source)))
    (if (or (= depth 0) (< roll 0.35d0))
        (choose-leaf source reactor has-value)
        (let* ((sign (choose source *operator-signs*))
               (left (choose-term source reactor has-value (1- depth)))
               (right (choose-term source reactor has-value (1- depth))))
          (make-operator-term sign left right)))))

(defun choose-state-name (source reactor)
  (choose source (list-state-names reactor)))

(defun write-risk (source reactor has-value)
  "A line that faults for some numbers."
  (let* ((kind (choose source '("divide" "index")))
         (name (choose-state-name source reactor))
         (term (choose-term source reactor has-value)))
    (if (string= kind "divide")
        (make-divide-line name term (choose source '(9 20 60)))
        (make-index-line name term 9))))

(defun write-setting (source reactor has-value)
  (let* ((name (choose-state-name source reactor))
         (term (choose-term source reactor has-value)))
    (make-set-line name term)))

(defun write-loop (source reactor has-value)
  (let* ((count (choose source '(0 1 2 3 7 19)))
         (body (write-statements source reactor has-value (draw-inclusive source 1 2) 0)))
    (make-loop-line count body)))

(defun write-send (source reactor has-value)
  (let* ((sign (choose source '("+%" "^")))
         (state-term (make-state-term (choose-state-name source reactor)))
         (other (choose-term source reactor has-value))
         (mixed (make-operator-term sign state-term other)))
    (make-send-line (choose source (reactor-outputs reactor)) mixed)))

(defun write-branch (source reactor has-value)
  (let* ((divisor (choose source '(2 3 4 5)))
         (tested (choose-term source reactor has-value 1))
         (rest (draw-below source divisor))
         (yes (write-statements source reactor has-value (draw-inclusive source 1 2) 0))
         (no (write-statements source reactor has-value (draw-inclusive source 0 2) 0)))
    (make-when-line tested divisor rest yes no)))

(defun write-statement (source reactor has-value depth)
  (let ((roll (draw-fraction source)))
    (cond
      ((< roll 0.05d0) (write-risk source reactor has-value))
      ((< roll 0.45d0) (write-setting source reactor has-value))
      ((and (< roll 0.52d0) (> depth 0)) (write-loop source reactor has-value))
      ((or (< roll 0.75d0) (= depth 0)) (write-send source reactor has-value))
      (t (write-branch source reactor has-value)))))

(defun write-statements (source reactor has-value count depth)
  (loop repeat count
        collect (write-statement source reactor has-value depth)))

(defun write-lines (writer reactor has-value count)
  "The lines of a reaction, with what the kind adds."
  (let ((source (writer-source writer)))
    (funcall (habits-add-lines (writer-habits writer))
             source
             (write-statements source reactor has-value count 1))))

(defun stir-state (source reactor)
  "Changes a state in a way that depends on how often and in which order it happens."
  (let* ((name (choose-state-name source reactor))
         (factor (make-number-term (choose source '(3 5 31 1103515245))))
         (times (make-operator-term "*%" (make-state-term name) factor))
         (addend (make-number-term (choose source '(1 7 12345)))))
    (make-set-line name (make-operator-term "+%" times addend))))

(defun choose-urgency (source)
  (choose source *urgencies*))

(defun write-start (writer reactor)
  "A list of the reaction on start, which half of the reactors have."
  (let ((source (writer-source writer)))
    (when (is-chosen source 0.5d0)
      (list (make-reaction :reactor reactor
                           :trigger :start
                           :lines (write-lines writer
                                               reactor
                                               nil
                                               (draw-inclusive source 1 3)))))))

(defun choose-periods (writer reactor)
  "The first reactor has a timer in any case."
  (let* ((source (writer-source writer))
         (periods (choose-some source '(1 2 3 4 5 6 8 12) (draw-inclusive source 0 2))))
    (if (and (eq reactor (first (writer-reactors writer))) (null periods))
        (list (choose source '(1 2 3)))
        periods)))

(defun write-timer (writer reactor period is-first)
  (let* ((source (writer-source writer))
         (stirring (stir-state source reactor))
         (statements (cons stirring
                           (write-lines writer reactor nil (draw-inclusive source 1 4)))))
    (when is-first
      (let ((note (make-send-line "notes" (choose-term source reactor nil))))
        (setf statements (append statements (list note)))))

    (make-reaction :reactor reactor
                   :trigger :every
                   :detail period
                   :lines statements
                   :priority (choose-urgency source))))

(defun write-timers (writer reactor)
  (let ((periods (choose-periods writer reactor))
        (is-first-reactor (eq reactor (first (writer-reactors writer)))))
    (loop for period in periods
          collect (write-timer writer
                               reactor
                               period
                               (and is-first-reactor (= period (first periods)))))))

(defun write-input (writer reactor input)
  (let* ((source (writer-source writer))
         (stirring (stir-state source reactor))
         (statements (cons stirring
                           (write-lines writer reactor t (draw-inclusive source 1 4))))
         (reaction (make-reaction :reactor reactor
                                  :trigger :input
                                  :detail input
                                  :lines statements
                                  :priority (choose-urgency source))))
    (setf (reaction-overrun reaction) (choose source *overruns*))

    reaction))

(defun fill-reactor (writer reactor)
  (let* ((source (writer-source writer))
         (reactions (append (write-start writer reactor)
                            (write-timers writer reactor)
                            (loop for input in (reactor-inputs reactor)
                                  collect (write-input writer reactor input)))))
    (setf (reactor-reactions reactor) (shuffle source reactions))
    (funcall (habits-finish-reactor (writer-habits writer)) source reactor)))

(defun fill-log (writer)
  (let* ((source (writer-source writer))
         (log (writer-log writer))
         (reactions (loop for input in (reactor-inputs log)
                          collect (make-reaction :reactor log
                                                 :trigger :input
                                                 :detail input
                                                 :priority (choose-urgency source)))))
    (setf (reactor-reactions log) (shuffle source reactions))))

(defun write-network (source habits)
  (let* ((value-count (draw-inclusive source 10 45))
         (log (make-reactor :name "Log" :states (list (cons "seen" 0))))
         (writer (make-writer :source source :habits habits :log log)))
    (setf (writer-reactors writer)
          (loop for index below (draw-inclusive source 1 4)
                collect (write-reactor source index)))
    (connect-reactors writer)

    (dolist (reactor (writer-reactors writer))
      (fill-reactor writer reactor))

    (fill-log writer)

    (make-network :order (shuffle source (append (writer-reactors writer) (list log)))
                  :wires (writer-wires writer)
                  :log log
                  :value-count value-count)))

(defun make-network-program (network course &key most-faults window)
  "The program of a network, which has to print and end as its course says. Without a course it
takes too long to be tried."
  (if course
      (make-program :text (print-network network)
                    :wanted (append (course-printed course)
                                    (loop repeat (course-fault-count course)
                                          collect "fault"))
                    :proof "Flow"
                    :most-faults most-faults
                    :window window
                    :answers-on-output t
                    :shared-files '("build.ves" "show.ves")
                    :exit-code (course-exit-code course))
      (make-program :untried (list :skipped "its model takes too long"))))

(defun write-program (seed)
  (let ((network (write-network (make-chance seed) (make-habits))))
    (make-network-program network (run-network network) :most-faults 2)))
