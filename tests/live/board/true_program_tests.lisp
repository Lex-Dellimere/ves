;;;; Programs that the simulated chip runs from the drive, with ves run and ves live at their cable.

(defpackage :true-program-tests
  (:use :cl :ves-base :ves-base/json :checks :made-projects :service :live-debugger :lateness
        :played-board :simulated-program :cases))

(in-package :true-program-tests)

;;; ves run

(defun read-greeting-program (greeting)
  "The usual program, faster, with a line of its own at its start."
  (read-source "hello"
               "on every 1s {"
               (format nil "on start {~%        Log::info(\"~A\")~%    }~%~%    on every 100ms {"
                       greeting)))

(defun check-first-program (program)
  (with-command (command "run")
    (await-errors command "running for 3 s" :seconds 60)

    (let ((said (command-errors command)))
      (check-that "the greeting comes first"
                  (< (search "the first program" said) (search "running for 1 s" said)))))

  (check-that "the board names Ves as its maker"
              (member "Ves" (simulated-program-names program) :test #'string=)))

(defun check-second-program ()
  (with-command (command "run")
    (await-errors command "the second program" :seconds 60)
    (await-errors command "running for 1 s" :seconds 60)
    (check-parts (command-errors command) "by itself")
    (check-that "nobody has to hold the button"
                (not (contains "Hold BOOTSEL" (command-errors command))))))

(defun pico-test-true-program-speaks-and-makes-room (kind)
  (with-simulated-board (board program kind)
    (write-project (read-greeting-program "the first program") :build (read-pico-build kind))
    (show-drive board)
    (check-first-program program)
    (write-project (read-greeting-program "the second program") :build (read-pico-build kind))
    (check-second-program)))

(defun test-true-program-names-the-place-of-a-fault ()
  (with-simulated-board (board program)
    (write-project (read-source "fault_in_a_call") :build (read-build-file))
    (show-drive board)

    (with-command (command "run")
      (await-errors command "src/main.ves:10" :seconds 60))))

;;; ves live

(defun build-true-program (service text build)
  (write-project text :build build)
  (check-that "the build"
              (read-field (ask service "build" "path" *light* "keeps_values" t) "succeeded")))

(defun await-link (service state &key (seconds 30))
  (check-same "the link" (read-field (await-event service "link" :seconds seconds) "state") state))

(defun run-true-program (service)
  "Runs the program that was built, and waits until the service speaks with it."
  (ask service "run")
  (await-link service "back" :seconds 60))

(defun call-with-true-program (function name kind words)
  (with-simulated-board (board program kind)
    (show-drive board)

    (with-service (service)
      (build-true-program service (read-source name) (apply #'read-pico-build kind words))
      (funcall function service program))))

(defmacro with-true-program ((service program name kind &key (words ''("Flow" "Errors")))
                             &body body)
  "Binds a service that has built the program with this name in sources/ for a simulated Pico or
Pico2, with these words replaced in its build.ves."
  `(call-with-true-program (lambda (,service ,program)
                             (declare (ignorable ,program))
                             ,@body)
                           ,name
                           ,kind
                           ,words))

(defun await-watched-value (service)
  (await-event service "watch"
               :wanted (lambda (given)
                         (find-json given "values" 0 "text"))
               :seconds 30))

;;; Changes that come while a reaction runs

(defun note-watched (service known)
  "Keeps the newest value of each watch under its number."
  (map nil
       (lambda (value)
         (setf (gethash (read-field value "watch") known) (read-whole value)))
       (read-field (await-event service "watch" :seconds 30) "values")))

(defun await-three-turns (service turns known)
  (note-watched service known)

  (loop with last = (+ (gethash turns known 0) 3)
        while (< (gethash turns known 0) last)
        do (note-watched service known)))

(defun check-kept-change (service number level turns known)
  "Gives whether the change had to wait for a reaction."
  (let ((answer (ask service "write" "name" "Hello.level" "text" (princ-to-string number))))
    (clear-events service)
    (await-three-turns service turns known)
    (check-same "the level after three turns" (gethash level known) number)

    (read-field answer "waits")))

(defun pico-test-true-program-keeps-a-change-that-comes-in-a-reaction (kind)
  (with-true-program (service program "busy" kind)
    (run-true-program service)
    (ask service "write" "name" "Hello.is_busy" "text" "true")

    (let ((level (start-watch service "Hello.level" "rate" 100))
          (turns (start-watch service "Hello.turns" "rate" 100))
          (known (make-hash-table)))
      (check-that "one of the changes came while the reaction ran"
                  (plusp (loop for number from 100 to 103
                               count (check-kept-change service number level turns known)))))

    (ask service "stop")))

;;; A cable that falls silent

(defun test-true-program-is-found-again-after-silence ()
  (with-true-program (service program "kept_hello" "Pico2")
    (run-true-program service)
    (start-watch service "Hello.seconds" "rate" 20)
    (await-event service "watch" :seconds 30)

    (setf (simulated-program-is-silent program) t)
    (await-link service "lost")
    (check-same "a write into the silence"
                (refusal-code service "write" "name" "Hello.step" "text" "5")
                4)

    (setf (simulated-program-is-silent program) nil)
    (await-link service "back")
    (await-watched-value service)
    (ask service "pause")
    (await-state service "paused")
    (ask service "continue")
    (await-text service "running for")
    (ask service "stop")))

;;; Watches, writes and pauses over the cable

(defun has-ability (service name)
  (find name (read-field (ask service "hello") "abilities") :test #'string=))

(defun check-abilities (service)
  (dolist (name '("watch" "write" "pause" "continue" "frames"))
    (check-that (format nil "it can ~A" name) (has-ability service name)))

  (dolist (name '("step" "stops" "keep_state"))
    (check-that (format nil "it can't ~A" name) (not (has-ability service name)))))

(defun await-number-above (service watch number)
  (read-whole (await-watched service watch
                             (lambda (value)
                               (> (read-whole value) number)))))

(defun check-watched-seconds (service watch)
  (let* ((first (await-number-above service watch 0))
         (later (await-number-above service watch first)))
    (check-that (format nil "the count goes from ~D to ~D" first later)
                (< first later (+ first 200)))))

(defun check-cable-writes (service watch)
  (check-same "the value after a write"
              (read-field (ask service "write" "name" "Hello.step" "text" "1000") "value" "text")
              "1000")
  (await-number-above service watch 1000)

  (ask service "write" "name" "mode" "text" "Fast")
  (await-text service "fast at")
  (check-same "a negative step" (refusal-code service "write" "name" "step" "text" "-1") 3)
  (check-parts (read-field (ask-refused service "write" "name" "marks.low" "text" "1") "message")
               "over the cable")

  (ask service "write" "name" "marks.next" "text" "258")
  (await-text service "next 258 low 5")
  (check-same "a step" (refusal-code service "step" "by" "line") 4))

(defun pause-program (service)
  "Gives the event of the stand."
  (ask service "pause")
  (await-state service "paused"))

(defun check-clocks (service)
  "The program stands twice. The time between counts once."
  (let ((first (pause-program service)))
    (ask service "continue")

    (let* ((second (pause-program service))
           (passed (- (read-field second "clock") (read-field first "clock"))))
      (check-that "the time since the start of the reaction fits the clock"
                  (<= 1 (read-field second "since") passed)))))

(defun read-output-until-line-end (service)
  "The next text of the program, with the pieces that belong to it."
  (loop for given = (await-event service "output")
        collect (read-field given "text") into pieces
        while (find-json given "open")
        finally (return (join-texts pieces))))

(defun read-line-with (service words)
  "The next line with these words, which the cable may cut at any letter."
  (loop for line = (read-output-until-line-end service)
        until (contains words line)
        finally (return line)))

(defun was-silent (service)
  "Whether the board left a question open. Its values are unknown then."
  (find "lost" (read-fields (list-given service "link") "state") :test #'string=))

(defun ask-for-kept-values (service)
  "What the reactors keep at this stand. A busy computer can make the board silent meanwhile."
  (loop
    (clear-events service)

    (let ((kept (read-field (ask service "frames") "kept")))
      (unless (was-silent service)
        (return kept)))

    (await-link service "back" :seconds 60)))

(defun check-raw-requests (service)
  "The cable gives the memory of the chip, but neither the registers nor what a read could change."
  (check-same "the registers" (refusal-code service "registers") 4)
  (check-same "the digits of 16 bytes"
              (length (read-field (ask service "memory" "address" "0x20000000" "count" 16) "bytes"))
              32)
  (check-same "a device" (refusal-code service "memory" "address" "0x40000000" "count" 4) 6))

(defun check-values-of-stand (service)
  (let ((kept (ask-for-kept-values service)))
    (check-same "the step" (read-shown kept "Hello.step") "1000")
    (check-same "the mode" (read-shown kept "Hello.mode") "Fast"))

  (check-raw-requests service)
  (ask service "continue")
  (check-same "faults" (list-given service "fault") '()))

(defun read-seconds (line)
  "The number in a line such as running for 14022 s."
  (parse-integer (third (split-words line))))

(defun collect-seconds (service)
  "The numbers of the whole lines that wait."
  (loop with line = ""
        for given in (list-given service "output")
        do (setf line (join-texts (list line (read-field given "text"))))
        unless (find-json given "open")
          when (contains "running for" line)
            collect (read-seconds line)
          end
          and do (setf line "")))

(defun await-more-seconds (service count)
  (loop for numbers = (collect-seconds service)
        until (>= (length numbers) count)
        do (take-message service 20)
        finally (return numbers)))

(defun check-lines-around-stand (service)
  "No line is lost, and the kept value is that of the last line. While a reaction runs it is the one
before, since a reaction gives its values back when it ends."
  (clear-events service)

  (let ((first (read-seconds (read-line-with service "running for"))))
    (ask service "pause")
    (keep-until service
                "state"
                :wanted (lambda (given)
                          (equal (read-field given "state") "paused")))

    (let* ((before (cons first (collect-seconds service)))
           (last (first (last before)))
           (kept (read-shown (read-field (ask service "frames") "kept") "Hello.seconds")))
      (unless (was-silent service)
        (check-that (format nil "~A is kept after the line of ~D" kept last)
                    (member (parse-integer kept) (list last (- last 1000)))))

      (ask service "continue")

      (let ((numbers (cons first (await-more-seconds service (+ (length before) 2)))))
        (check-same "the lines around a stand"
                    numbers
                    (loop for index from 0 below (length numbers)
                          collect (+ first (* 1000 index))))))))

(defun pico-test-true-program-is-watched-over-the-cable (kind)
  (with-true-program (service program "kept_hello" kind)
    (let ((watch (start-watch service "Hello.seconds" "rate" 20)))
      (ask service "run")
      (check-abilities service)
      (await-link service "back" :seconds 60)
      (check-watched-seconds service watch)
      (check-cable-writes service watch)
      (check-clocks service)
      (check-values-of-stand service)
      (check-lines-around-stand service)
      (ask service "stop")
      (check-same "the end"
                  (read-field (await-event service "ended" :seconds 60) "reason")
                  "stop"))))

(defun pico-test-true-program-stands-while-it-writes-a-line (kind)
  "The answer of the board has to wait behind the line, so the line has to end first."
  (with-true-program (service program "long_lines" kind)
    (run-true-program service)

    (loop repeat 12
          do (pause-program service)
             (check-same "the link" (list-given service "link") '())
             (ask service "continue"))

    (ask service "stop")))

;;; Runs of reactions

(defun collect-runs (service number)
  "The begins and the delays of a reaction, 40 or more of them."
  (loop with begins = '()
        with delays = '()
        while (< (length begins) 40)
        do (let ((given (await-event service "reactions"
                                     :wanted (lambda (given) (find-json given "runs"))
                                     :seconds 60)))
             (check-same "runs that were left out" (read-field given "skipped") 0)

             (loop for run across (read-field given "runs")
                   when (= (read-field run "reaction") number)
                     do (setf begins (append begins (coerce (read-field run "begins") 'list)))
                        (setf delays (append delays (coerce (read-field run "delays") 'list)))))
        finally (return (values begins delays))))

(defun check-due-times (begins delays)
  "A run may be late, since a line of the log waits up to 2 ms for USB, and its due time never is."
  (let ((due-times (mapcar #'- begins delays)))
    (check-that (format nil "~A are due 20 ms apart" due-times)
                (loop for (before after) on due-times
                      while after
                      always (< 19900000 (- after before) 20100000)))))

(defun pico-test-true-program-tells-when-its-reactions-ran (kind)
  (with-true-program (service program "two_beats" kind)
    (let* ((listed (read-field (ask service "reactions" "rate" 5) "reactions"))
           (number (read-field (find-named listed "on every 20ms") "reaction")))
      (run-true-program service)

      (multiple-value-bind (begins delays) (collect-runs service number)
        (check-due-times begins delays)
        (check-that (format nil "~A are below 3 ms" delays)
                    (every (lambda (delay) (< delay 3000000)) delays))))

    (ask service "reactions" "rate" 0)
    (ask service "stop")))

;;; Ends

(defparameter *short-faults* '("limit = 3, within = 1s" "limit = 1, within = 60s")
  "One fault in a minute is borne, and the second ends the program.")

(defun check-last-fault (service)
  (let ((ended (await-event service "ended" :seconds 60)))
    (check-same "the reason" (read-field ended "reason") "fault")
    (check-same "the code" (read-field ended "code") 1)
    (check-same "the line" (read-field ended "fault" "place" "start" "line") 8))

  (await-state service "faulted")

  (multiple-value-bind (watch value) (start-watch service "Hello.sum")
    (check-that "the last value can still be read" (>= (read-whole value) 7))
    (ask service "unwatch" "watch" watch)))

(defun pico-test-true-program-tells-that-its-last-fault-ended-it (kind)
  (with-true-program (service program "faults_twice" kind :words *short-faults*)
    (ask service "run")

    (loop repeat 2
          do (check-last-fault service)
             (clear-events service)
             (ask service "run")
             (await-state service "loading"))

    (await-event service "ended" :seconds 60)
    (clear-events service)
    (ask service "stop")
    (check-same "a second end" (list-given service "ended") '())
    (ask service "run")
    (await-event service "ended" :seconds 60)))

(defun test-true-program-gives-its-first-value-after-many-calls ()
  (with-true-program (service program "faults_twice" "Pico2" :words *short-faults*)
    (setf (simulated-program-lateness program) (make-lateness))
    (ask service "run")
    (await-event service "ended" :seconds 60)
    (check-same "three watches"
                (loop repeat 3
                      collect (find-json (nth-value 1 (start-watch service "Hello.sum")) "text"))
                '("16" "16" "16"))))

(defun hold-service (service seconds)
  "All that comes meanwhile waits for the service together."
  (sb-posix:kill (service-id service) sb-posix:sigstop)
  (sleep seconds)
  (sb-posix:kill (service-id service) sb-posix:sigcont))

(defun check-last-rounds (service)
  (let ((value (nth-value 1 (start-watch service "Hello.rounds"))))
    (check-that "the last value can still be read"
                (member (find-json value "text") '("4" "5") :test #'equal))))

(defun test-true-program-starts-and-ends-in-one-moment ()
  "What the loader says, the first answer of the board and its end reach the service together."
  (with-true-program (service program "ends" "Pico2")
    (ask service "run")
    (await-text service "Copying the program")
    (hold-service service 5)
    (await-event service "ended" :seconds 60)
    (check-last-rounds service)))

(defun test-true-program-tells-that-it-has-ended ()
  (with-true-program (service program "ends" "Pico2")
    (ask service "run")

    (let ((ended (await-event service "ended" :seconds 60)))
      (check-same "the reason" (read-field ended "reason") "exit")
      (check-same "the code" (read-field ended "code") 0))

    (check-same "why it is idle" (read-field (await-state service "idle") "reason") "ended")
    (check-last-rounds service)))
