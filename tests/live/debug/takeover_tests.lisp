;;;; A changed program takes over the state of the one that runs.

(defpackage :takeover-tests
  (:use :cl :ves-base :ves-base/json :checks :live-debugger :made-projects :service))

(in-package :takeover-tests)

(defun read-changed-program ()
  "The program before with a faster count, a wider limit and one more value."
  (read-source "before"
               "count = count +| 1" "count = count +| 1000"
               "var limit: u16 = 5" (format nil "var limit: u32 = 5~%    var extra: u8 = 1")
               "limit = 9" (format nil "limit = 10~%                extra = 2")
               "\"starts\"" "\"starts again\""))

(defun await-count-above (service watch number)
  (read-whole (await-watched service watch
                             (lambda (value)
                               (> (read-whole value) number)))))

(defun start-count-watch (service)
  (start-watch service "Main.count" "rate" 30))

(defun check-takeover (told)
  (check-same "what is kept"
              (list-names-of (read-field told "kept"))
              '("Main.count" "Main.mode" "Main.spots" "Main.word"))

  (let ((fresh (read-field told "fresh")))
    (check-same "what starts afresh"
                (list-names-of fresh)
                '("Main.even" "Main.extra" "Main.limit"))

    (loop for (name reason) in '(("Main.limit" "its type changed")
                                 ("Main.extra" "it is new")
                                 ("Main.even"
                                  "its type has a rule that only the program can test"))
          do (check-same name (read-field (find-named fresh name) "reason") reason)))

  (check-that "the program stood for less than 5 ms" (< 0 (read-field told "stood") 5000000)))

(defun check-failed-build (service name text board)
  "A build with an error leaves the program running."
  (let ((folder (make-project name text :board board)))
    (check-same "a build with an error"
                (read-field (ask service "build" "path" folder "keeps_values" t) "succeeded")
                nil)
    (check-same "a takeover without a program" (refusal-code service "run" "keep_state" t) 4)))

(defun take-over (service name text board line)
  "The stop at the line moves with the build. Gives what became of the values."
  (set-stops service line)
  (send-request service "build"
                "path" (make-project name text :board board)
                "keeps_values" t)

  (let ((told (ask service "run" "keep_state" t)))
    (check-same "the line that was asked for"
                (read-field (await-event service "stops") "lines" 0 "wanted")
                line)

    told))

(defun check-kept-values (service)
  (let ((kept (read-field (ask service "frames") "kept")))
    (loop for (name text) in '(("Main.mode" "Level(77)")
                               ("Main.word" "\"hello\"")
                               ("Main.limit" "5")
                               ("Main.extra" "1"))
          do (check-same name (read-shown kept name) text)))

  (check-same "the last item of a long list"
              (read-field (read-value service "Main.spots[199]") "text")
              "Spot { x = 4, y = -5 }"))

(defun check-stand-after-takeover (service line)
  (set-stops service line)
  (await-pause service "line")
  (check-same "a takeover while the program stands" (refusal-code service "run" "keep_state" t) 4)
  (set-stops service)
  (ask service "step" "by" "out")
  (await-pause service "step")
  (check-kept-values service))

(defun check-whole-takeover (board)
  (let ((before (read-source "before"))
        (after (read-changed-program))
        (name "takeover"))
    (with-service (service)
      (build-kept service name before :board board)
      (ask service "run")

      (let* ((watch (start-count-watch service))
             (first (await-count-above service watch 5)))
        (check-failed-build service name (replace-text after "Main {" "Main {{") board)

        (let ((count (await-count-above service watch first)))
          (check-takeover (take-over service name after board (find-line before "limit = 9")))
          (check-that "the count goes on from where it was"
                      (<= count (mod (await-count-above service watch 1000) 1000)))))

      (check-stand-after-takeover service (find-line after "count = count")))))

(defun test-live-takes-over ()
  (check-whole-takeover nil))

(defun board-test-board-takes-over (board)
  (check-whole-takeover board))

;;; Builds and starts that fail

(defun check-state-is-kept (service name text watch)
  "The program that was right takes over from the one that still runs."
  (build-kept service name text)

  (let ((told (ask service "run" "keep_state" t)))
    (check-that "the count is kept"
                (find "Main.count" (read-field told "kept")
                      :key (lambda (value) (read-field value "name"))
                      :test #'string=)))

  (check-that "it goes on from where it was"
              (> (read-whole (await-watched service watch
                                            (lambda (value)
                                              (find-json value "text"))))
                 20)))

(defun check-refused-takeover (service words)
  (let ((refusal (ask-refused service "run" "keep_state" t)))
    (check-same "the code" (read-field refusal "code") 4)
    (check-parts (read-field refusal "message") words)))

(defun test-live-says-that-a-failed-build-left-no-program ()
  (let ((text (read-source "before"))
        (name "failed_build"))
    (with-service (service)
      (build-kept service name text)
      (ask service "run")

      (let ((watch (start-count-watch service)))
        (await-count-above service watch 20)
        (check-failed-build service
                            name
                            (read-source "before" "count = count +| 1" "count = nobody")
                            nil)
        (check-refused-takeover service "the last build made no program")
        (check-state-is-kept service name text watch)))))

(defun test-live-keeps-the-state-of-a-failed-start ()
  (let ((text (read-source "before"))
        (name "failed_start"))
    (with-service (service)
      (build-kept service name text)
      (ask service "run")

      (let ((watch (start-count-watch service)))
        (await-count-above service watch 20)
        (build-kept service name (read-source "before" "Log::info(\"starts\")" "Linux::exit(4)"))
        (check-refused-takeover service "in its start")
        (check-state-is-kept service name text watch)))))

;;; A pause that the end of a program overtakes is no pause of the next one.

(defun pause-and-stop (service watch)
  (ask service "run")
  (await-count-above service watch 2)

  (destructuring-bind (pause stop) (send-together service "pause" "stop")
    (declare (ignore pause))

    (check-that "the stop" (nth-value 1 (find-json (await-answer service stop) "result"))))

  (await-event service "ended")
  (clear-events service))

(defun check-free-start (board)
  (with-service (service)
    (build-kept service "free" (read-source "before") :board board)

    (let ((watch (start-count-watch service)))
      (loop repeat 3
            do (pause-and-stop service watch))

      (ask service "run")
      (keep-until service "watch"
                  :wanted (lambda (given)
                            (> (read-whole (read-field given "values" 0)) 2)))
      (check-that "the next program runs freely" (not (has-paused service))))))

(defun test-live-starts-free-after-a-pause ()
  (check-free-start nil))

(defun board-test-board-starts-free-after-a-pause (board)
  (check-free-start board))

;;; A layout whose list gets smaller. The kept count is too large for it then.

(defun test-live-starts-a-changed-layout-afresh ()
  (let* ((name "layout")
         (owner "    owns packet: Packet = block")
         (kept (format nil "    var kept: u32 = 0~%~A" owner))
         (text (read-source "fields" owner kept))
         (smaller (read-source "fields"
                               owner kept
                               "[u8; ..4]" "[u8; ..3]"
                               "    last: u8" (format nil "    more: u8 at byte 4~%    last: u8"))))
    (with-service (service)
      (build-kept service name text)
      (ask service "run")
      (await-text service "size 2")
      (ask service "write" "name" "block.count" "text" "4")
      (await-text service "size 4")

      (build-kept service name text)
      (check-that "the same layout is kept"
                  (find-named (read-field (ask service "run" "keep_state" t) "kept") "block"))
      (await-text service "size 4")

      (build-kept service name smaller)
      (check-same "what starts afresh"
                  (read-field (ask service "run" "keep_state" t) "fresh")
                  (vector (make-json-object "name" "block" "reason" "its type changed")))
      (await-text service "size 2"))))
