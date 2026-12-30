;;;; When each reaction ran, how long it took and how late it came, as ves live tells it.

(defpackage :reaction-tests
  (:use :cl :ves-base :ves-base/json :checks :live-debugger :made-projects :parts :service))

(in-package :reaction-tests)

(defparameter *sleep* "Linux::wait_until(Linux::time_now() +% 12_000_000)")

(defun read-runs-program (wait &rest words)
  "Beats every 5 ms, and what waits as WAIT says every 50 ms."
  (apply #'read-source "runs" "WAIT" wait words))

(defun read-hurried-program (turns)
  "Ends with 7 after so many reactions, 0.02 ms apart."
  (read-source "hurries" "WANTED" turns))

;;; What the service tells

(defun find-reaction (listed reactor name)
  (or (find-if (lambda (reaction)
                 (and (string= (read-field reaction "reactor") reactor)
                      (string= (read-field reaction "name") name)))
               (read-field listed "reactions"))
      (error "there is no ~A ~A" reactor name)))

(defun reaction-number (listed reactor name)
  (read-field (find-reaction listed reactor name) "reaction"))

(defun check-counts (run)
  "Each list of a run has an entry for each time."
  (dolist (name '("begins" "takes" "delays"))
    (let ((entries (find-json run name)))
      (when entries
        (check-same (format nil "how many ~A there are" name)
                    (length entries)
                    (read-field run "count"))))))

(defun await-runs (service &key (seconds 10))
  "The next event that brings runs."
  (let ((given (await-event service "reactions"
                            :wanted (lambda (given)
                                      (find-json given "runs"))
                            :seconds seconds)))
    (map nil #'check-counts (read-field given "runs"))

    given))

(defun find-run (given number)
  "The runs of one reaction in an event, or NIL."
  (find number (read-field given "runs")
        :key (lambda (run) (read-field run "reaction"))))

(defun list-entries (given number name)
  "The entries of a reaction in an event as a list, or none."
  (coerce (or (find-json (find-run given number) name) #()) 'list))

(defun find-middle (numbers)
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun list-gaps (numbers)
  (loop for (before after) on numbers
        while after
        collect (- after before)))

;;; Runs of a program that beats

(defun check-known (listed text)
  (check-same "how many reactions there are" (length (read-field listed "reactions")) 3)

  (let ((beat (find-reaction listed "Main" "on every 5ms"))
        (wait (find-reaction listed "Main" "on every 50ms"))
        (sink (find-reaction listed "Sink" "on input beats(beat)")))
    (check-same "the period" (read-field beat "every") 5000000)
    (check-same "the limit" (read-field beat "limit") 4000000)
    (check-same "the line"
                (read-field beat "place" "start" "line")
                (find-line text "on every 5ms"))
    (check-same "the longer period" (read-field wait "every") 50000000)
    (check-that "it has no limit" (not (find-json wait "limit")))
    (check-that "an input has no period" (not (find-json sink "every")))))

(defun check-late-count (run)
  "A run is late when it comes half a millisecond after its time."
  (check-same "how many runs are late"
              (count-if (lambda (delay) (>= delay 500000)) (read-field run "delays"))
              (read-field run "late")))

(defstruct sum
  "What the events told of one reaction so far."
  (begins '())
  (count 0)
  (late 0))

(defun add-event (sum given number)
  (let ((run (find-run given number)))
    (when run
      (check-late-count run)
      (setf (sum-begins sum) (append (sum-begins sum) (list-entries given number "begins")))
      (incf (sum-count sum) (read-field run "count"))
      (incf (sum-late sum) (read-field run "late")))))

(defun collect-beats (service beat wait)
  (let ((sum (make-sum)))
    (loop repeat 8
          for given = (await-runs service)
          do (check-same "runs that were left out" (read-field given "skipped") 0)
             (add-event sum given beat)

             (dolist (took (list-entries given wait "takes"))
               (check-that (format nil "a wait of 12 ms took ~D ns" took)
                           (<= 12000000 took 99999999))))

    sum))

(defun check-beats (sum)
  (let ((begins (sum-begins sum)))
    (check-that "the times rise" (apply #'<= begins))
    (check-that (format nil "~D beats came, ~D of them late" (length begins) (sum-late sum))
                (and (> (length begins) 40) (> (sum-late sum) 5)))
    (check-that (format nil "the first beat came at ~D ns" (first begins))
                (<= 5000000 (first begins) 54999999))))

(defun check-count-at-pause (service sum beat)
  "Each run is told before the stand, but for one that has not ended."
  (ask service "pause")
  (add-event sum (await-runs service) beat)
  (await-pause service "asked")

  (let ((count (read-whole (read-value service "Main.count"))))
    (check-that (format nil "~D beats told, ~D counted" (sum-count sum) count)
                (<= (sum-count sum) count (1+ (sum-count sum))))))

(defun test-live-tells-when-reactions-ran ()
  (let ((text (read-runs-program *sleep*)))
    (with-service (service)
      (build-kept service "runs" text)

      (let* ((listed (ask service "reactions" "rate" 20))
             (beat (reaction-number listed "Main" "on every 5ms"))
             (wait (reaction-number listed "Main" "on every 50ms")))
        (check-known listed text)
        (ask service "run")

        (let ((sum (collect-beats service beat wait)))
          (check-beats sum)
          (check-count-at-pause service sum beat)))

      (check-same "no more of it" (ask service "reactions" "rate" 0) (make-json-object))
      (ask service "continue")
      (sleep 0.2)
      (ask service "hello")
      (check-same "events after that" (list-given service "reactions") '()))))

;;; A stand inside a run does not count for it.

(defun find-open-run (service number)
  "When the run began that the last event tells of without an end."
  (let ((given (first (last (list-given service "reactions")))))
    (read-field (find-run given number) "open")))

(defun await-ended-run (service number)
  (loop for given = (await-runs service)
        for run = (find-run given number)
        until (and run (plusp (read-field run "count")))
        finally (return run)))

(defun test-live-leaves-a-stand-out-of-a-run ()
  (let ((text (read-runs-program "none")))
    (with-service (service)
      (build-kept service "stand" text)

      (let ((number (reaction-number (ask service "reactions" "rate" 20) "Main" "on every 5ms")))
        (set-stops service (make-stop-line (find-line text "count = count") "after" 20))
        (ask service "run")
        (await-state service "running")

        (let* ((state (keep-until service "state"
                                  :wanted (lambda (given)
                                            (string= (read-field given "state") "paused"))))
               (began (find-open-run service number)))
          (check-that "the stand is inside the run"
                      (<= 0 (- (read-field state "clock") began) 49999999))
          (await-pause service "line")
          (sleep 0.3)
          (set-stops service)
          (ask service "continue")

          (let ((run (await-ended-run service number)))
            (check-same "when the run began" (read-field run "begins" 0) began)
            (check-that "the stand does not count" (< (read-field run "takes" 0) 100000000))))))))

;;; Many runs

(defun test-live-tells-every-run-before-the-end ()
  (with-service (service)
    (build-kept service "end" (read-hurried-program "300"))
    (ask service "reactions" "rate" 1)
    (ask service "run")
    (ask service "hello")
    (check-same "the end" (read-field (keep-until service "ended") "code") 7)

    (let ((runs (loop for given in (list-given service "reactions")
                      append (coerce (or (find-json given "runs") #()) 'list))))
      (check-same "all runs"
                  (loop for run in runs sum (read-field run "count"))
                  300)
      (check-that "the last one never ended" (find-json (first (last runs)) "open")))))

(defun check-sum (run)
  (flet ((read-part (name)
           (read-field run name)))
    (check-that "a sum has no single times" (not (find-json run "begins")))
    (check-that "its first comes before its last" (< (read-part "first") (read-part "last")))
    (check-that "its times fit each other"
                (<= (read-part "longest")
                    (read-part "sum")
                    (- (read-part "last") (read-part "first"))))
    (check-that "not more are late than there are" (<= (read-part "late") (read-part "count")))
    (check-that "one has a delay" (plusp (read-part "longest_delay")))))

(defun is-summed-up (run)
  (multiple-value-bind (is-whole is-there) (find-json run "whole")
    (and is-there (not is-whole))))

(defun test-live-sums-up-many-runs ()
  (with-service (service)
    (build-kept service "many" (read-hurried-program "4_000_000_000"))
    (ask service "reactions" "rate" 2)
    (ask service "run")

    (check-same "events that sum up"
                (loop repeat 3
                      for given = (await-runs service)
                      for run = (find-run given 1)
                      do (check-that "thousands of runs"
                                     (> (+ (read-field run "count") (read-field given "skipped"))
                                        5000))
                      when (is-summed-up run)
                        do (check-sum run)
                        and count t)
                3)))

;;; Builds and boards

(defun test-live-tells-the-reactions-of-a-new-build ()
  (with-service (service)
    (build-kept service "new" (read-runs-program "none"))
    (ask service "reactions" "rate" 20)
    (ask service "run")
    (await-runs service)

    (let ((folder (make-project "new" (read-runs-program "none" "50ms" "40ms"))))
      (send-request service "build" "path" folder "keeps_values" t)
      (ask service "run" "keep_state" t))

    (let* ((listed (await-event service "reactions"
                                :wanted (lambda (given)
                                          (find-json given "reactions"))))
           (number (reaction-number listed "Main" "on every 40ms")))
      (check-that "the changed reaction ran"
                  (loop repeat 4
                        for given = (await-runs service)
                        count (find-run given number) into found
                        finally (return (plusp found)))))))

(defun test-live-needs-kept-values-for-reactions ()
  (with-service (service)
    (let ((folder (make-project "plain" (read-runs-program "none" "deadline 4ms" ""))))
      (check-that "a plain build"
                  (read-field (ask service "build" "path" folder) "succeeded"))
      (check-that "it can't tell reactions"
                  (not (find "reactions" (read-field (ask service "hello") "abilities")
                             :test #'string=)))
      (check-same "a request for them" (refusal-code service "reactions" "rate" 10) 4))))

(defun collect-times (service number)
  "The begins and the delays of a reaction in five events."
  (loop repeat 5
        for given = (await-runs service :seconds 15)
        do (check-same "runs that were left out" (read-field given "skipped") 0)
        append (list-entries given number "begins") into begins
        append (list-entries given number "delays") into delays
        finally (return (values begins delays))))

(defun list-spans (given number)
  "The begin and the length of each run of a reaction in an event."
  (mapcar #'list (list-entries given number "begins") (list-entries given number "takes")))

(defun collect-spans (service quick slow)
  "The spans of two reactions, until the slow one ran six times."
  (loop for given = (await-runs service :seconds 30)
        do (check-same "runs that were left out" (read-field given "skipped") 0)
        append (list-spans given quick) into quick-spans
        append (list-spans given slow) into slow-spans
        until (>= (length slow-spans) 6)
        finally (return (values quick-spans slow-spans))))

(defun is-inside (inner outer)
  (destructuring-bind ((begin length) (outer-begin outer-length)) (list inner outer)
    (<= outer-begin begin (+ begin length) (+ outer-begin outer-length))))

(defun count-inside (spans outer)
  (count-if (lambda (span) (is-inside span outer)) spans))

(defun check-inner-runs (quick slow)
  "A slow run of 12 ms holds two or three beats of 5 ms, and their time counts for both."
  (dolist (outer slow)
    (let ((count (count-inside quick outer)))
      (check-that (format nil "a slow run takes ~D ns" (second outer))
                  (<= 12000000 (second outer) 20000000))
      (check-that (format nil "~D beats ran inside a slow run" count) (<= 2 count 4)))))

(defun board-test-board-tells-of-a-run-inside-another (board)
  (with-service (service)
    (build-kept service "inner_runs" (read-source "inner_runs") :board board)

    (let ((listed (ask service "reactions" "rate" 5)))
      (ask service "run")
      (multiple-value-bind (quick slow)
          (collect-spans service
                         (reaction-number listed "Quick" "on every 5ms")
                         (reaction-number listed "Slow" "on every 50ms"))
        (check-inner-runs quick slow)))))

(defun board-test-board-tells-when-reactions-ran (board)
  (when (string= board "QemuPC")
    (skip-part "a debugger can't read the clock of a PC"))

  (with-service (service)
    (build-kept service "runs" (read-runs-program "none" "deadline 4ms" "") :board board)

    (let ((number (reaction-number (ask service "reactions" "rate" 5) "Main" "on every 5ms")))
      (ask service "run")

      (multiple-value-bind (begins delays) (collect-times service number)
        (let ((gaps (list-gaps begins)))
          (check-that "the usual delay is below 1 ms" (<= 0 (find-middle delays) 999999))
          (check-that "many beats came" (> (length gaps) 20))
          (check-that (format nil "the usual gap is ~D ns" (find-middle gaps))
                      (< 4000000 (find-middle gaps) 6000000)))

        (ask service "pause")

        (let ((clock (read-field (await-pause service "asked") "clock")))
          (check-that "the stand comes soon after the last beat"
                      (<= 0 (- clock (first (last begins))) 999999999)))))))
