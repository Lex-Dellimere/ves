;;;; Traces and replays that an editor asks for in ves live.

(defpackage :editor-trace-tests
  (:use :cl :ves-base :ves-base/json :checks :live-debugger :made-projects :service :tracing))

(in-package :editor-trace-tests)

(defun check-refusals (service folder)
  "A trace needs a program with its values kept, and a replay a trace."
  (ask service "build" "path" folder)
  (check-same "a trace of a plain build" (refusal-code service "run" "traces" t) 4)

  (ask service "build" "path" folder "keeps_values" t)
  (check-same "what is missing"
              (set-difference '("traces" "replays")
                              (coerce (read-field (ask service "hello") "abilities") 'list)
                              :test #'string=)
              '())
  (check-same "a replay without a trace" (refusal-code service "run" "replays" t) 6)
  (check-same "both at once" (refusal-code service "run" "traces" t "replays" t) 3))

(defun record (service folder)
  (ask service "run" "traces" t "arguments" (vector "one" "two words"))
  (check-same "a write into a traced program"
              (refusal-code service "write" "name" "nothing" "text" "1")
              4)
  (ask service "input" "text" (format nil "hello~%"))
  (await-text service "hello")
  (ask service "input" "text" "" "ends" t)

  (let ((told (await-event service "trace")))
    (check-same "the inputs" (read-field told "inputs") 2)
    (check-same "the outputs" (read-field told "outputs") 1)
    (check-that "nothing is wrong with it" (not (find-json told "problem"))))

  (check-same "the end" (read-field (await-event service "ended") "code") 4)
  (check-parts (read-trace folder) "words \"one\" \"two words\"" "end 4"))

(defun replay-record (service)
  (ask service "run" "replays" t)
  (await-text service "hello")

  (let ((told (await-event service "trace")))
    (check-same "that it is the same" (read-field told "same") t)
    (check-same "its inputs" (read-field told "inputs") 2))

  (check-same "the end" (read-field (await-event service "ended") "reason") "exit"))

(defun replay-changed-record (service folder)
  (let ((path (write-project-file folder
                                  "typed.trace"
                                  (replace-text (read-trace folder)
                                                "read 0 \"hello"
                                                "read 0 \"other"))))
    (ask service "run" "replays" path))

  (let ((told (await-event service "trace")))
    (check-same "that it is another output" (read-field told "same") nil)
    (check-same "the difference"
                (loop for name in '("wanted" "got" "line")
                      collect (read-field told "difference" name))
                (list (format nil "hello~%") (format nil "other~%") 4))))

(defun test-an-editor-records-and-replays ()
  (with-service (service)
    (let ((folder (make-project "editor" (read-source "pieces"))))
      (check-refusals service folder)
      (check-that "the reactions are known"
                  (plusp (length (read-field (ask service "reactions" "rate" 60) "reactions"))))
      (record service folder)
      (replay-record service)
      (replay-changed-record service folder)
      (keep-until service "ended")
      (check-that "a traced program tells no runs"
                  (notany (lambda (event) (find-json event "params" "runs"))
                          (service-events service))))))

;;; Stands in a replay

(defun record-turns (service folder)
  "The program stands for half a second in the middle."
  (ask service "run" "traces" t)
  (await-text service "turn 3 after 3")
  (ask service "pause")
  (await-state service "paused")
  (sleep 0.5)
  (ask service "continue")
  (await-text service "turn 9 after 9")
  (ask service "stop")
  (check-that "many outputs" (> (read-field (await-event service "trace") "outputs") 40))
  (check-parts (read-trace folder) "\"9\"" "end signal 9"))

(defun stand-at-turns (service)
  (loop for turn from 1 to 3
        do (await-pause service "line")
           (check-same "the turn"
                       (read-shown (read-field (ask service "frames") "kept") "Main.turns")
                       (princ-to-string turn))

           (when (= turn 3)
             (set-stops service))

           (ask service "continue")))

(defun replay-turns (service)
  (set-stops service 11)
  (ask service "run" "replays" t)
  (stand-at-turns service)
  (await-text service "turn 9 after 9")
  (await-pause service "trace")
  (ask service "continue")
  (check-same "that it is the same" (read-field (await-event service "trace") "same") t)
  (check-same "the end" (read-field (await-event service "ended") "reason") "trace"))

(defun test-an-editor-stops-in-a-replay ()
  (with-service (service)
    (let ((folder (build-kept service "turns" (read-source "ticker"))))
      (record-turns service folder)
      (replay-turns service)
      (replay-turns service))))
