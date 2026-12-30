;;;; Values that a client watches and changes while the program runs.

(defpackage :watch-tests
  (:use :cl :ves-base :ves-base/json :checks :live-debugger :made-projects :parts :service))

(in-package :watch-tests)

(defun make-inner-place (text)
  "A place inside the reaction of Main."
  (let ((line (find-line text "count = count")))
    (make-place "src/main.ves" line 8 line 8)))

(defun has-text (wanted)
  "A test for a value that shows this text."
  (lambda (value)
    (equal (find-json value "text") wanted)))

(defun is-at-least (wanted)
  (lambda (value)
    (>= (read-whole value) wanted)))

(defun check-written (service name given shown)
  (let ((answer (ask service "write" "name" name "text" given)))
    (check-same (format nil "~A after ~A" name given) (read-field answer "value" "text") shown)

    (read-field answer "waits")))

(defun check-refused (service name given code words)
  (let ((refusal (ask-refused service "write" "name" name "text" given)))
    (check-same (format nil "~A = ~A" name given) (read-field refusal "code") code)
    (check-parts (read-field refusal "message") words)))

;;; Watching

(defparameter *writes*
  '(("Main.drive.speed" "3.25" "3.25 m per s")
    ("drive.speed" "4 m per s" "4.0 m per s")
    ("drive.turns" "77" "77")
    ("share" "55" "55")
    ("is_on" "true" "true")
    ("pace" "Fast" "Fast")))

(defparameter *refused-writes*
  '(("share" "101" 3 "holds 0..100")
    ("count" "-1" 3 "holds 0..4294967295")
    ("count" "x" 3 "whole number")
    ("pace" "Level" 3 "holds a value")
    ("pace" "Quick" 3 "no case")
    ("is_on" "1" 3 "true or false")
    ("drive" "3" 3 "only a number")
    ("even" "8" 3 "has a rule")
    ("span.low" "1" 3 "has a rule")
    ("result" "3" 6 "only what a reactor keeps")
    ("drive.turns" "40000" 3 "holds -32768..32767")))

(defstruct watches
  "The numbers of the watches of a reactor's count, a local and a field."
  count
  local
  speed)

(defun start-watches (service place)
  "The program runs after two of them, and the third comes while it does."
  (multiple-value-bind (count value) (start-watch service "count" "place" place "rate" 20)
    (check-same "the whole name" (read-field value "name") "Main.count")
    (check-same "why it has no value" (read-field value "missing") "no program runs")

    (let ((local (start-watch service "result" "rate" 20)))
      (ask service "run")
      (await-watched service count (lambda (value) (find-json value "text")))
      (await-watched service count (is-at-least 1))
      (check-same "a local of a function"
                  (read-field (await-watched service local (constantly t)) "missing")
                  "exists only inside twice")

      (multiple-value-bind (speed value) (start-watch service "drive.speed" "place" place)
        (check-same "the whole name of a field" (read-field value "name") "Main.drive.speed")
        (check-same "its value"
                    (read-field (await-watched service speed (constantly t)) "text")
                    "2.5 m per s")

        (make-watches :count count :local local :speed speed)))))

(defun check-writes (service watches place)
  (check-same "a watch of nothing" (refusal-code service "watch" "name" "nobody") 6)

  (loop for (name given shown) in *writes*
        do (check-written service name given shown))

  (await-watched service (watches-speed watches) (has-text "4.0 m per s"))

  (let ((trim (start-watch service "drive.trim" "place" place)))
    (await-watched service trim (has-text "1.25"))

    (loop for (name given code words) in *refused-writes*
          do (check-refused service name given code words))

    (ask service "unwatch" "watch" trim)
    (check-same "a watch that has gone" (refusal-code service "unwatch" "watch" trim) 6))

  (ask service "write" "name" "count" "text" "100_000")
  (await-watched service (watches-count watches) (is-at-least 100000))
  (await-text service "changed at"))

(defun check-stand (service watches line)
  "At a stand all values come at once, and they fit each other."
  (set-stops service line)
  (await-pause service "line")

  (let ((values (read-field (await-event service "watch") "values")))
    (flet ((read-watched (watch)
             (read-whole (find watch values
                               :key (lambda (value) (read-field value "watch"))))))
      (check-same "the watches"
                  (sort (read-fields values "watch") #'<)
                  (sort (list (watches-count watches)
                              (watches-local watches)
                              (watches-speed watches))
                        #'<))
      (check-same "a local that is twice the count"
                  (read-watched (watches-local watches))
                  (* 2 (read-watched (watches-count watches))))))

  (check-same "a write waits for the reaction" (check-written service "count" "7" "7") t)
  (set-stops service)
  (ask service "continue")
  (await-watched service (watches-count watches)
                 (lambda (value)
                   (< (read-whole value) 1000))))

(defun watch-and-write (service text)
  (let* ((place (make-inner-place text))
         (watches (start-watches service place)))
    (check-writes service watches place)
    (check-stand service watches (1+ (find-line text "result = value")))))

(defun test-live-watches-and-writes ()
  (let ((text (read-source "keeps")))
    (with-service (service)
      (build-kept service "watch" text)
      (watch-and-write service text)
      (ask service "stop")
      (await-event service "ended"))))

(defun board-test-board-watches-and-writes (board)
  (let ((text (read-source "keeps")))
    (with-service (service)
      (build-kept service "watch" text :board board)
      (watch-and-write service text))))

;;; Lengths

(defun check-watched-length (service text)
  (multiple-value-bind (watch value) (start-watch service "length(Main.line)" "rate" 30)
    (check-same "the name" (read-field value "name") "length(Main.line)")
    (ask service "run")
    (await-watched service watch (is-at-least 10))
    (await-watched service watch (has-text "40")))

  (set-stops service (find-line text "Log::info(\"size"))
  (await-pause service "line")

  (let ((value (read-value service "length(words)")))
    (check-same "its type" (read-field value "type") "usize")
    (check-same "the length" (read-field value "text") "40")
    (check-that "a length has no parts" (not (find-json value "parts")))))

(defun test-live-watches-a-length ()
  (let ((text (read-source "lengths")))
    (with-service (service)
      (build-kept service "length" text)
      (check-watched-length service text))))

(defun board-test-board-watches-a-length (board)
  (let ((text (read-source "lengths")))
    (with-service (service)
      (build-kept service "length" text :board board)
      (check-watched-length service text))))

;;; Fields of a layout, and numbers with limits

(defparameter *field-writes*
  '(("block.last" "77" "77")
    ("block.port" "513" "513")
    ("block.wide" "67305985" "67305985")
    ("block.low" "2" "2")
    ("block.mode" "Off" "Off")
    ("block.trim" "3" "3")
    ("block.trim" "-4" "-4")
    ("block.count" "4" "4")
    ("block.items[1]" "9" "9")
    ("block.pairs[0]" "513" "513")
    ("block.inner.two" "258" "258")
    ("block.is_on" "false" "false")
    ("level" "-2.5" "-2.5")
    ("level" "2.5" "2.5")
    ("fine" "0.5" "0.5")))

(defparameter *refused-field-writes*
  '(("level" "1000" "Level holds -2.5..2.5")
    ("level" "-2.6" "holds")
    ("fine" "0.4" "Fine holds 0.5..")
    ("fine" "-1" "holds")
    ("level" "nan" "a number")
    ("block.count" "5" "a list with room for 4")
    ("block.count" "200" "a list with room for 4")
    ("block.low" "8" "the field has only 3 bits")
    ("block.trim" "4" "the field has only 3 bits")
    ("block.trim" "-5" "the field has only 3 bits")))

(defparameter *changed-line* "size 4 last 77 port 513 wide 67305985 behind 0")

(defun check-whole-layout (service)
  (check-same "the whole layout"
              (read-field (read-value service "block") "text")
              (format nil "Packet { count = 4, items = [0, 9, 0, 0], last = 77, port = 513, ~
                           wide = 67305985, low = 2, mode = Off, trim = -4, ~
                           is_on = false, inner = Inner { one = 3, two = 258 }, ~
                           pairs = [513, 600] }"))
  (check-same "an item" (read-field (read-value service "block.items[1]") "text") "9")
  (check-same "one of a pair" (read-field (read-value service "block.pairs[1]") "text") "600"))

(defun change-fields (service)
  (ask service "run")
  (await-text service "size 2 last 1 port 4660 wide 16909060 behind 0")
  (await-text service "low 5 mode 1 trim -2 two 1286 level 1")

  (loop for (name given shown) in *field-writes*
        do (check-written service name given shown))

  (ask service "write" "name" "free" "text" "-3.0e9")
  (await-text service *changed-line*)
  (await-text service "low 2 mode 2 trim -4 two 258 level 2.5")

  (loop for (name given words) in *refused-field-writes*
        do (check-refused service name given 3 words))

  (await-text service *changed-line*)
  (ask service "pause")
  (await-state service "paused")
  (check-whole-layout service))

(defun test-live-changes-fields-of-a-layout ()
  (with-service (service)
    (build-kept service "layout" (read-source "fields"))
    (change-fields service)))

(defun board-test-board-changes-fields-of-a-layout (board)
  (with-service (service)
    (build-kept service "layout" (read-source "fields") :board board)
    (change-fields service)))

;;; Writes while reactions run

(defun board-test-board-keeps-a-write-while-reactions-interrupt (board)
  (with-service (service)
    (build-kept service "interrupted"
                (read-source "interrupted" "LENGTH" "300_000" "SHORT" "10_000")
                :board board)
    (ask service "run")
    (start-watch service "Main.limit")

    (loop for number from 1 to 12
          for text = (princ-to-string number)
          do (ask service "write" "name" "Main.limit" "text" text)
             (await-event service "watch"
                          :wanted (lambda (given)
                                    (equal (find-json given "values" 0 "text") text))))))

(defun board-test-board-takes-a-write-before-the-program-runs (board)
  "The firmware of a PC works for a while first, and needs its time while the write waits."
  (with-service (service)
    (build-kept service "early"
                (read-source "interrupted" "LENGTH" "300_000" "SHORT" "10_000")
                :board board)
    (ask service "run")
    (ask service "write" "name" "Main.turns" "text" "1000000")
    (start-watch service "Main.turns")
    (await-event service "watch"
                 :wanted (lambda (given)
                           (<= 1000000 (parse-integer (find-json given "values" 0 "text")))))))

(defconstant +longest-round+ 60 "Seconds, on a computer with much other work.")

(defun measure-round (service)
  "The seconds that the long reaction takes."
  (await-text service "turn 1 " :seconds +longest-round+)

  (let ((start (get-internal-real-time)))
    (await-text service "turn 3 " :seconds (* 2 +longest-round+))
    (/ (- (get-internal-real-time) start) 2 internal-time-units-per-second)))

(defun find-patience (round)
  "The seconds to wait for what comes at the end of a reaction that takes so long."
  (max 20 (* 5 round)))

(defun write-twice (service number round)
  "The first write waits for the reaction. The second comes to a service that sleeps meanwhile."
  (sleep (/ round 4))
  (check-that "a write during a reaction waits"
              (read-field (ask service "write"
                               "name" "Main.limit"
                               "text" (princ-to-string number))
                          "waits"))
  (sb-posix:kill (service-id service) sb-posix:sigstop)

  (let ((second (send-request service "write" "name" "Main.other" "text" "7")))
    (sleep (* round 3/2))
    (sb-posix:kill (service-id service) sb-posix:sigcont)
    (await-answer service second :seconds (find-patience round))))

(defun go-on-after-two-writes (service)
  (ask service "run")

  (let ((round (measure-round service)))
    (dolist (number '(1000 2000 3000))
      (clear-events service)
      (write-twice service number round)
      (keep-until service "output"
                  :wanted (lambda (given)
                            (contains (format nil "held ~D" (+ number 7))
                                      (read-field given "text")))
                  :seconds (find-patience round))
      (check-that "the program never stands" (not (has-paused service))))))

(defun test-live-goes-on-after-two-writes ()
  (with-service (service)
    (build-kept service "two_writes" (read-source "long" "LENGTH" "150_000_000"))
    (go-on-after-two-writes service)))

(defun board-test-board-goes-on-after-two-writes (board)
  (with-service (service)
    (build-kept service "two_writes" (read-source "long" "LENGTH" "600_000") :board board)
    (go-on-after-two-writes service)))
