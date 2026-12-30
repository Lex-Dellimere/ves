;;;; Where a program stands under ves live: at lines, at its start, at a fault and when asked.

(defpackage :stand-tests
  (:use :cl :ves-base :ves-base/json :checks :live-debugger :made-projects :service))

(in-package :stand-tests)

(defun list-functions (frames)
  (read-fields frames "function"))

(defun read-line-of (given)
  (read-field given "place" "start" "line"))

(defun check-stand (given line function)
  (check-same "the file" (read-field given "place" "file") "src/main.ves")
  (check-same "the line" (read-line-of given) line)
  (check-same "the function" (read-field given "function") function))

(defun list-parts (service value)
  "What a value holds, by its handle."
  (ask service "read" "handle" (read-field value "handle")))

;;; Lines

(defun check-set-lines (service line blank)
  "A stop on an empty line goes to the line before it, and one behind the end is not set."
  (let ((lines (set-stops service line blank 5000)))
    (check-same "the lines" (read-fields lines "line") (list line (1- blank) 5000))
    (check-same "which are set" (read-fields lines "set") '(t t nil))))

(defun check-car (service car)
  (check-same "its type" (read-field car "type") "Car")
  (check-that "it has a value" (not (find-json car "missing")))

  (let* ((whole (list-parts service car))
         (parts (read-field whole "values"))
         (place (list-parts service (find-named parts "place"))))
    (check-same "how many fields it has" (read-field whole "total") 5)
    (check-same "the mode" (read-shown parts "mode") "Moving(7)")
    (check-same "the speed" (read-shown parts "speed") "2.5 m per s")
    (check-same "the fields of the place"
                (loop for part across (read-field place "values")
                      collect (list (read-field part "name")
                                    (read-field part "text")
                                    (read-field part "type")))
                '(("x" "3" "i32") ("y" "-4" "i32")))))

(defun check-numbers (service numbers)
  (check-same "the list" (read-field numbers "text") "[1, 2, 3, 4]")
  (check-same "how many items it has" (read-field numbers "parts") 4)

  (let ((part (ask service "read"
                   "handle" (read-field numbers "handle")
                   "first" 2
                   "count" 1)))
    (check-same "all items" (read-field part "total") 4)
    (check-same "the one asked for" (read-fields (read-field part "values") "name") '("[2]"))
    (check-same "its value" (read-fields (read-field part "values") "text") '("3")))

  (check-same "an item by its name"
              (read-field (read-value service "numbers[1]" "frame" 2) "text")
              "2"))

(defun check-frames (service)
  "Gives the handle of a value, which is gone after the next step."
  (let* ((found (ask service "frames"))
         (frames (read-field found "frames"))
         (values (read-field (aref frames 2) "values"))
         (car (find-named values "car")))
    (check-same "the calls" (list-functions frames) '("square" "sum_to" "Main on start"))
    (check-car service car)
    (check-numbers service (find-named values "numbers"))
    (check-same "a name that nobody knows" (refusal-code service "read" "name" "nobody") 6)
    (check-that "what the reactor keeps"
                (starts-with "Car {" (read-shown (read-field found "kept") "Main.car")))

    (read-field car "handle")))

(defun check-steps (service)
  (ask service "step" "by" "into")
  (check-same "a step into" (read-field (await-pause service "step") "function") "pick")
  (ask service "step" "by" "out")
  (check-same "a step out" (read-field (await-pause service "step") "function") "Main on start")
  (ask service "step" "by" "line")
  (await-pause service "step")
  (check-same "a step to nowhere" (refusal-code service "step" "by" "nowhere") 3))

(defun test-live-stops-at-lines ()
  (let* ((text (read-source "car"))
         (line (find-line text "result = wrap"))
         (blank (+ 2 (find-line text "car.seen = Nothing"))))
    (with-service (service)
      (build-kept service "lines" text)
      (check-set-lines service line blank)
      (ask service "run")

      (let ((state (await-pause service "line")))
        (check-stand state line "square")
        (check-same "the reaction" (read-field state "reaction") "Main on start"))

      (let ((handle (check-frames service)))
        (set-stops service blank)
        (ask service "continue")
        (check-same "the second stand"
                    (read-line-of (await-pause service "line"))
                    (1- blank))
        (check-same "a handle that nobody gave"
                    (refusal-code service "read" "handle" (+ handle 1000))
                    6))

      (check-steps service)
      (ask service "continue")

      (let ((end (await-event service "ended")))
        (check-same "the end" (read-field end "reason") "exit")
        (check-same "its code" (read-field end "code") 3)))))

(defun test-live-keeps-the-lines-over-a-build ()
  (let* ((text (read-source "car"))
         (line (find-line text "best = max(")))
    (with-service (service)
      (build-kept service "again" text)
      (set-stops service line)
      (build-kept service "again" (format nil "~%~%~A" text))

      (let ((told (read-field (await-event service "stops") "lines" 0)))
        (check-same "the line that was asked for" (read-field told "wanted") line)
        (check-same "that it is set" (read-field told "set") t)))))

;;; The values of the reactor are those that its reaction works on, also in what it calls.

(defun test-live-shows-what-a-reaction-holds ()
  (let ((text (read-source "mean")))
    (with-service (service)
      (build-kept service "held" text)
      (set-stops service (find-line text "total = list"))
      (ask service "run")

      (loop for place from 1 to 3
            for count from 6
            do (await-pause service "line")

               (let ((kept (read-field (ask service "frames") "kept")))
                 (check-same "the place" (read-shown kept "Main.place") (princ-to-string place))
                 (check-same "the count" (read-shown kept "Main.count") (princ-to-string count)))

               (check-same "the count by its name"
                           (read-whole (read-value service "Main.count"))
                           count)
               (ask service "continue")))))

;;; The output comes before the stand that follows it, also to a client that was away.

(defun go-on-while-service-sleeps (service)
  (ask service "continue")
  (sb-posix:kill (service-id service) sb-posix:sigstop)
  (sleep 0.4)
  (sb-posix:kill (service-id service) sb-posix:sigcont))

(defun test-live-tells-the-output-before-the-stop ()
  (let ((text (read-source "speaks")))
    (with-service (service)
      (build-kept service "order" text)
      (set-stops service (find-line text "turns | 0"))
      (ask service "run")
      (await-pause service "line")

      (loop for turn from 2 to 4
            do (clear-events service)
               (go-on-while-service-sleeps service)
               (keep-until service "state"
                           :wanted (lambda (given)
                                     (string/= (read-field given "state") "running")))
               (check-same "the output before the stop"
                           (collect-text service "output")
                           (format nil "before ~D~%" turn))))))

;;; The start

(defun test-live-stands-first ()
  (let ((text (read-source "car")))
    (with-service (service)
      (build-kept service "first" text)
      (ask service "run" "stands_first" t)
      (check-same "the first line"
                  (read-line-of (await-pause service "start"))
                  (find-line text "numbers: [u32; 4]"))
      (ask service "step" "by" "line")
      (await-pause service "step")
      (ask service "stop")
      (await-event service "ended" :wanted (is-ended-by "stop")))))

;;; Faults

(defun check-fault (service)
  (let* ((fault (await-event service "fault"))
         (inputs (read-field fault "inputs")))
    (check-same "the code" (read-field fault "code") "V0504")
    (check-same "the reaction" (read-field fault "reaction") "Main on every 5ms")
    (check-same "the place" (read-field fault "place" "start") (make-point 1 12))
    (check-same "the index" (read-shown inputs "place") "4")
    (check-same "the list" (read-shown inputs "list") "[1, 2, 3, 4]")
    (check-same "the place of the stand"
                (read-field (await-pause service "fault") "place")
                (read-field fault "place"))))

(defun test-live-tells-a-fault ()
  (with-service (service)
    (build-kept service "fault" (read-source "fault"))
    (ask service "run")
    (check-fault service)
    (ask service "continue")
    (await-event service "fault")
    (await-pause service "fault")
    (ask service "continue")

    (let ((end (await-event service "ended")))
      (check-same "the end" (read-field end "reason") "fault")
      (check-same "its code" (read-field end "code") 1))

    (check-same "faults after the end" (list-given service "fault") '())))

;;; A pause that a person asks for

(defun read-count (service)
  "The count that the reactor keeps."
  (read-whole (find-named (read-field (ask service "frames") "kept") "Main.count")))

(defun check-pause (service)
  "Gives the count at the stand."
  (await-state service "running")
  (sleep 0.05)
  (ask service "pause")
  (await-pause service "asked")
  (check-same "a pause of a program that stands" (refusal-code service "pause") 4)

  (read-count service))

(defun check-line-of-running-program (service line first)
  "A line is set while the program runs. By then it has counted on."
  (check-same "that the line is set" (read-fields (set-stops service line) "set") '(t))
  (check-same "the line" (read-line-of (await-pause service "line")) line)

  (let ((values (read-field (ask service "frames") "frames" 0 "values")))
    (check-that "the count went on" (> (read-whole (find-named values "count")) first))))

(defun test-live-pauses-and-changes-lines ()
  (let ((text (read-source "timer" "60 ->" "6000 ->")))
    (with-service (service)
      (build-kept service "pause" text)
      (ask service "run")

      (let ((first (check-pause service)))
        (ask service "continue")
        (sleep 0.05)
        (check-line-of-running-program service (find-line text "count = count") first))

      (set-stops service)
      (ask service "continue")
      (sleep 0.1)
      (check-that "nothing holds the program any more" (not (has-paused service)))
      (end-with-service service))))

;;; Boards

(defun check-stand-on-board (service)
  (check-same "the function"
              (read-field (await-pause service "line") "function")
              "item_at")

  (let* ((found (ask service "frames"))
         (frames (read-field found "frames")))
    (check-same "the calls" (list-functions frames) '("item_at" "Main on every 100ms"))
    (check-same "the index" (read-shown (read-field (aref frames 0) "values") "place") "1")
    (check-same "what the reactor keeps"
                (read-shown (read-field found "kept") "Main.point")
                "Point { x = 5, y = -4 }"))

  (ask service "step" "by" "out")
  (await-pause service "step"))

(defun check-fault-on-board (service)
  (ask service "continue")

  (let ((fault (await-event service "fault")))
    (check-same "the code" (read-field fault "code") "V0504")
    (check-same "the index" (read-shown (read-field fault "inputs") "place") "4"))

  (await-pause service "fault"))

(defun board-test-board-live (board)
  (let ((text (read-source "on_board")))
    (with-service (service)
      (build-kept service "live" text :board board)
      (check-that "it can step" (find "step" (read-field (ask service "hello") "abilities")
                                      :test #'string=))
      (set-stops service (find-line text "found = list"))
      (ask service "run")
      (check-stand-on-board service)
      (set-stops service)
      (check-fault-on-board service)

      (ask service "stop")
      (await-event service "ended" :wanted (is-ended-by "stop"))
      (ask service "run" "stands_first" t)
      (await-pause service "start")
      (ask service "continue")
      (await-state service "running")
      (sleep 0.05)
      (ask service "pause")
      (await-state service "paused")
      (end-with-service service))))
