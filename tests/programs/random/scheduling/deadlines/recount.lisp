;;;; The parts of each sum of a report that count less than the rule of deadlines asks for.

(defpackage :deadlines-recount
  (:use :cl :ves-base :ves-base/json :deadlines-writer)
  (:import-from :ves-base/patterns #:replace-matches)
  (:import-from :deadlines-text #:number-with #:*cycles*)
  (:export #:recount-timed #:is-raised))

(in-package :deadlines-recount)

(defparameter *entry* 37
  "The cycles that the way into a handler costs at least.")

(defparameter *standing* 25)

(defparameter *thread-level* 16)

(defparameter *way-words* "the way into and out of the line of ")

(defparameter *beginnings*
  '("until the schedule wakes" "what is left of the start" "interrupts held in"))

(defstruct rule
  "What the program says of its reactions. Each of the lists holds conses of the name of a reaction
in the report and a value, and the levels are a table by name."
  (timers (list (cons "Keeper on every 50ms" (* 50000 *cycles*))))
  (raised '())
  (lines '())
  (raws '())
  (inputs '())
  (sent '())
  (levels (make-hash-table :test #'equal)))

(defstruct window
  "One sum of a deadline: its parts and how often each runs."
  (parts '())
  (runs '())
  (length 0)
  (before-trigger 0))

(defun is-raised (timer-or-input-level)
  "Whether a timer or an input interrupts others. The reactor Keeper has a timer without a number,
so each one with a number does."
  (and timer-or-input-level t))

(defun put-last (entries key value)
  "The entries with this value, at the place of its key or else at the end."
  (if (assoc key entries :test #'equal)
      (loop for entry in entries
            collect (if (equal (car entry) key)
                        (cons key value)
                        entry))
      (append entries (list (cons key value)))))

(defun find-level (rule name)
  (or (gethash name (rule-levels rule))
      (error "no level for ~a" name)))

(defun find-value (entries name &optional (default 0))
  (let ((entry (assoc name entries :test #'equal)))
    (if entry (cdr entry) default)))

(defun list-sent (part)
  (loop for output in (part-outputs part)
        collect (cons (output-name output) (output-count output))))

(defun note-timer (rule part-name part timer)
  (let ((name (format nil "~a on every ~a" part-name (number-with (timer-period timer))))
        (value (* (timer-period timer) *cycles*)))
    (if (is-raised (timer-level timer))
        (progn (setf (rule-raised rule) (put-last (rule-raised rule) name value))
               (setf (gethash name (rule-levels rule)) (timer-level timer)))
        (progn (setf (rule-timers rule) (put-last (rule-timers rule) name value))
               (setf (gethash name (rule-levels rule)) *thread-level*)))

    (setf (rule-sent rule) (put-last (rule-sent rule) name (list-sent part)))))

(defun note-line (rule part-name part line)
  (let ((name (format nil "~a on interrupt ~a" part-name (line-name line))))
    (setf (rule-lines rule) (put-last (rule-lines rule) name (* (line-gap line) *cycles*)))
    (setf (gethash name (rule-levels rule)) (line-level line))
    (setf (rule-sent rule) (put-last (rule-sent rule) name (list-sent part)))))

(defun note-input (rule part-name input)
  (let ((name (format nil "~a on input from~a" part-name (input-name input))))
    (setf (gethash name (rule-levels rule))
          (if (is-raised (input-level input))
              (input-level input)
              *thread-level*))))

(defun read-rule (program)
  (let ((rule (make-rule)))
    (loop for part in (timed-program-parts program)
          for index from 0
          for part-name = (format nil "Part~d" index)
          do (dolist (timer (part-timers part))
               (note-timer rule part-name part timer))
             (dolist (line (part-lines part))
               (note-line rule part-name part line))
             (dolist (input (part-inputs part))
               (note-input rule part-name input)
               (setf (rule-inputs rule)
                     (append (rule-inputs rule)
                             (list (cons (format nil "~a on input from~a"
                                                 part-name (input-name input))
                                         (input-name input)))))))

    (dolist (line (timed-program-lines program))
      (when (line-is-raw line)
        (let ((name (format nil "interrupt ~a" (line-name line)))
              (value (* (line-gap line) *cycles*)))
          (setf (rule-raws rule) (put-last (rule-raws rule) name value))
          (setf (gethash name (rule-levels rule)) (line-level line)))))

    (setf (rule-lines rule) (append (rule-lines rule) (rule-raws rule)))

    rule))

(defun read-parts (deadline)
  "The parts without what stands for the gap, and 2 when the sum is counted twice for it."
  (let ((parts '())
        (twice 1))
    (loop for part across (find-json deadline "parts")
          for what = (replace-matches " on line \\d+" (find-json part "what") "")
          do (cond
               ((starts-with "the gap" what) (setf twice 2))
               ((not (starts-with "until the clock comes" what))
                (setf parts (put-last parts
                                      what
                                      (cons (find-json part "runs")
                                            (find-json part "cycles")))))))

    (values parts twice)))

(defun add-up-window (rule deadline)
  (multiple-value-bind (parts twice) (read-parts deadline)
    (let* ((sum (floor (loop for (nil runs . cycles) in parts
                             sum (* runs cycles))
                       twice))
           (runs (loop for (what runs . nil) in parts
                       collect (cons what (floor runs twice))))
           (starts (loop for (what . count) in runs
                         unless (or (assoc what (rule-raws rule) :test #'equal)
                                    (starts-with "a round of" what)
                                    (starts-with "the way into" what))
                           sum count)))
      (make-window :parts parts
                   :runs runs
                   :length (+ sum (* *standing* (1+ starts)))
                   :before-trigger (find-json deadline "before_trigger")))))

(defun list-schedule-runs (rule window)
  "What the timers of the schedule and its rounds have to run in a window of the thread."
  (let* ((trigger (min (window-length window) (window-before-trigger window)))
         (asked (loop for (name . period) in (rule-timers rule)
                      collect (cons name (1+ (floor trigger period))))))
    (append asked
            (list (cons "a round of the schedule that moves the time on"
                        (loop for (nil . count) in asked
                              sum count))))))

(defun list-handler-runs (rule level length)
  "What the lines, the raised timers and the clock have to run."
  (let ((asked '())
        (clock (1+ (loop for (nil . gap) in (rule-lines rule)
                         sum (1+ (floor length gap))))))
    (loop for (name . gap) in (rule-lines rule)
          when (<= (find-level rule name) level)
            do (push (cons name (1+ (floor length gap))) asked)
               (push (cons (format nil "~a, which comes too soon and turns its line off" name)
                           (+ (floor length gap) 2))
                     asked))

    (loop for (name . period) in (rule-raised rule)
          do (incf clock (1+ (floor length period)))
             (when (<= (find-level rule name) level)
               (push (cons (format nil "~a on its own interrupt line" name)
                           (1+ (floor length period)))
                     asked)))

    (reverse (cons (cons "the interrupt of the clock" clock) asked))))

(defun list-way-runs (rule window)
  "The way into and out of a line is taken for each timer of the level of the line."
  (loop for (name . nil) in (window-runs window)
        when (starts-with *way-words* name)
          collect (let ((first-name (subseq name (length *way-words*))))
                    (cons name
                          (* 2 (loop for (timer . period) in (rule-raised rule)
                                     when (= (find-level rule timer)
                                             (find-level rule first-name))
                                       sum (1+ (floor (window-length window) period))))))))

(defun find-sender-runs (asked sender)
  (find-value asked
              sender
              (find-value asked (format nil "~a on its own interrupt line" sender))))

(defun add-input-runs (rule asked)
  "Adds what each input of the thread runs, after its senders."
  (loop for (name . input-name) in (rule-inputs rule)
        when (= (find-level rule name) *thread-level*)
          do (setf asked
                   (put-last asked
                             name
                             (loop for (sender . outputs) in (rule-sent rule)
                                   for output = (assoc input-name outputs :test #'equal)
                                   when output
                                     sum (* (cdr output) (find-sender-runs asked sender))))))

  asked)

(defun list-asked-runs (rule window level)
  "A cons of each part that the sum has to have and the least runs of it, in one list."
  (let ((asked '()))
    (loop for (name . count) in (append (when (= level *thread-level*)
                                          (list-schedule-runs rule window))
                                        (list-handler-runs rule level (window-length window))
                                        (list-way-runs rule window))
          do (setf asked (put-last asked name count)))

    (if (= level *thread-level*)
        (add-input-runs rule asked)
        asked)))

(defun list-window-complaints (deadline window level)
  "What the sum misses at its beginning and where the clock comes late."
  (let ((name (find-json deadline "name"))
        (is-begun (some (lambda (run)
                          (some (lambda (beginning) (starts-with beginning (car run)))
                                *beginnings*))
                        (window-runs window)))
        (is-late (some (lambda (part) (starts-with "until the clock" (find-json part "what")))
                       (find-json deadline "parts"))))
    (append (unless is-begun
              (list (format nil "~a: nothing stands for the beginning of the window" name)))
            (when (and (< level *thread-level*) (contains " on every " name) (not is-late))
              (list (format nil "~a: the clock is never late" name))))))

(defun list-cost-complaints (rule report deadline window)
  "The handlers that cost less than their code and the way into it."
  (loop for function across (find-json report "functions")
        for name = (find-json function "name")
        for least = (+ (or (find-json function "cycles" "value") 0) *entry*)
        for part = (assoc name (window-parts window) :test #'equal)
        when (and (assoc name (rule-lines rule) :test #'equal)
                  part
                  (< (cddr part) least))
          collect (format nil "~a: ~a costs less than itself and entry"
                          (find-json deadline "name") name)))

(defun recount-deadline (rule report deadline)
  (let ((name (find-json deadline "name"))
        (level (find-level rule (find-json deadline "name"))))
    (unless (or (not (nth-value 1 (find-json deadline "bound")))
                (and (contains " on input " name) (< level *thread-level*)))
      (let ((window (add-up-window rule deadline)))
        (append (list-window-complaints deadline window level)
                (list-cost-complaints rule report deadline window)
                (loop for (what . least) in (list-asked-runs rule window level)
                      for runs = (find-value (window-runs window) what)
                      when (< runs least)
                        collect (format nil "~a: ~a ~d times, not ~d" name what runs least)))))))

(defun recount-timed (program report)
  "The complaints about the sums of the report, or NIL."
  (let ((rule (read-rule program)))
    (loop for deadline across (find-json report "deadlines")
          append (recount-deadline rule report deadline))))
