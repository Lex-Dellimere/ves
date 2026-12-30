;;;; ves debug on programs of this computer: values, steps, stops and faults.

(defpackage :dialog-tests
  (:use :cl :ves-base :ves-base/patterns :checks :dialog :made-projects :projects))

(in-package :dialog-tests)

;;; Values

(defun check-first-names (dialog)
  (let ((names (check-says dialog "names"
                           "place = Point { x = 3, y = -4 }"
                           "mode = Moving(7)"
                           "speed = 2.5 m per s"
                           "seen = Some(9)"
                           "level = 0.1")))
    (check-lacks names "numbers" "total")))

(defun check-shown-parts (dialog)
  (check-says dialog "show car.place.y" "car.place.y: i32 = -4")
  (check-says dialog "show car.mode.Moving" ": u16 = 7")
  (check-says dialog "show car.mode.Failed" "no such part")
  (check-says dialog "show car.wheels" "no field of this name")
  (check-says dialog "show nothing" "no such name"))

(defun check-names-before-loop (dialog)
  (let ((names (check-says dialog "names"
                           "numbers: [u32; 4] = [1, 2, 3, 4]"
                           "total: u32 = 30"
                           "best: u32 = 30"
                           "mode = Failed((3, true))"
                           "seen = Nothing"
                           "words: Bounded<u8, 16> = \"hi \\\"you\\\"\\n\""
                           "rest: Bounded<u16, 4> = Bounded()")))
    (check-lacks names "step"))

  (check-says dialog "show numbers[3]" ": u32 = 4")
  (check-says dialog "show numbers[4]" "fewer items")
  (check-says dialog "values" "Main.car: Car = Car { place = Point {"))

(defun check-loop (dialog)
  (check-says dialog "next" "car.place.y = step as i32")
  (check-says dialog "names" "step: usize = 1")
  (check-says dialog "next" "car.place.y = step as i32")
  (check-says dialog "names" "step: usize = 2")
  (check-says dialog "next" "car.place.y = step as i32")
  (check-says dialog "next" "Bounded::append(rest, 500)"))

(defun test-dialog-shows-values ()
  (let ((car (read-source "car")))
    (with-dialog (dialog "values" car)
      (check-parts (dialog-first dialog)
                   (format nil "src/main.ves:~D in Main on start"
                           (1+ (find-line car "numbers: [u32; 4]"))))
      (check-first-names dialog)
      (check-shown-parts dialog)

      (set-stop dialog car "for step in")
      (check-says dialog "go" "for step in 1..3")
      (check-names-before-loop dialog)
      (check-loop dialog)

      (check-says dialog "next" "Linux::exit(3)")
      (check-says dialog "names" "rest: Bounded<u16, 4> = [500]")
      (check-says dialog "go" "The program ended with 3.")
      (check-end-code dialog 3))))

(defun test-dialog-tells-a-name-without-a-value-from-an-unknown-one ()
  (let ((counts (read-source "counts")))
    (with-dialog (dialog "absent" counts)
      (set-stop dialog counts "more = ")
      (check-says dialog "go" "more = value")
      (check-says dialog "show more" "the name has no value here")
      (check-says dialog "show nobody" "no such name is known here")
      (check-says dialog "show value" "value: u32 = ")
      (check-says dialog "next" "wrap(more")
      (check-says dialog "show more" "more: ")
      (end-dialog dialog))))

(defun test-dialog-shows-what-a-reaction-holds ()
  "The values of the reactor are those that its reaction works on, also in what it calls."
  (let ((mean (read-source "mean")))
    (with-dialog (dialog "held" mean)
      (set-stop dialog mean "total = list")

      (loop for turn below 3
            do (check-says dialog "go" "total = list")
               (check-says dialog "values"
                           "Main.last: [i32; 4] = [24, "
                           (format nil "Main.place: Place = ~D" (+ turn 1))
                           (format nil "Main.count: u32 = ~D" (+ turn 6)))
               (check-says dialog "show Main.count" (format nil "= ~D" (+ turn 6))))

      (set-stop dialog mean "Linux::exit")
      (check-says dialog "go" "Linux::exit")
      (check-says dialog "values" "Main.place: Place = 3" "Main.count: u32 = 9")
      (check-says dialog "go" "The program ended with 9.")
      (check-end-code dialog 9))))

(defun test-dialog-shows-a-length ()
  (let* ((lengths (read-source "lengths"))
         (line (1+ (find-line lengths "Log::info(\"size"))))
    (with-dialog (dialog "length" lengths)
      (check-says dialog
                  (format nil "stop ~D when length(words) > 6" line)
                  (format nil "Holds at src/main.ves:~D when length(words) > 6" line))
      (check-says dialog "go" "Log::info(\"size")
      (check-says dialog "show length(words)" "length(words): usize = 7")
      (check-says dialog "show length(marks)" "length(marks): usize = 6")
      (check-says dialog "show length(size)" "only a list has a length")
      (check-says dialog "show length(nobody)" "no such name is known here")
      (check-says dialog "up" "show(line)")
      (check-says dialog "show length( line )" "usize = 7")
      (end-dialog dialog))))

;;; Steps

(defun test-dialog-steps ()
  (with-dialog (dialog "steps" (read-source "car"))
    (check-says dialog "next" "total = sum_to(numbers, 3)")
    (check-says dialog "into" "in sum_to")
    (check-says dialog "into" "in square" "result = wrap")
    (check-same "the calls" (list-calls dialog) '("square" "sum_to" "Main on start"))

    (check-says dialog "up" "in sum_to")
    (check-says dialog "names"
                "index: usize = 0"
                "total: u32 = 0"
                "numbers: [u32; ..16] = [1, 2, 3, 4]")
    (check-says dialog "down" "in square")

    (check-says dialog "out" "in sum_to")
    (check-says dialog "out" "total = sum_to(numbers, 3)")
    (check-says dialog "next" "car.place.x = 5")
    (say dialog "next")
    (say dialog "next")
    (check-says dialog "next" "best = pick(")
    (check-says dialog "next" "var words")
    (end-dialog dialog)))

(defun test-dialog-steps-past-deeper-calls-of-the-same-function ()
  (with-dialog (dialog "deep" (read-source "sum"))
    (check-says dialog "into" "in sum" "when number")
    (check-says dialog "next" "rest = sum(number - 1)")
    (check-says dialog "next" "rest +% number")
    (check-says dialog "names" "number: u64 = 1000" "rest: u64 = 499500")
    (check-says dialog "out" "total = sum(1000)")

    (check-says dialog "stop sum" "when number")
    (check-says dialog "stops" "src/main.ves:2")
    (say dialog "clear sum")
    (check-says dialog "clear sum" "no stop line")
    (end-dialog dialog)))

(defun test-dialog-helps-who-comes-from-another-debugger ()
  (with-dialog (dialog "others" (read-source "sum"))
    (check-says dialog "print number" "print is show here.")
    (check-says dialog "bt" "bt is calls here.")
    (check-lacks (check-says dialog "prin" "There is no such command." "show NAME")
                 "is show here")

    (check-says dialog "stop nowhere" "There is no function nowhere.")
    (check-says dialog "stop src/other.ves:3" "The program has no file src/other.ves.")
    (check-says dialog "stop 4000" "The program has no statement there.")

    (say dialog "stop sum")
    (check-says dialog "c" "in sum")
    (check-says dialog "stops" "src/main.ves:2")
    (check-says dialog "stop 3" "Holds at")
    (check-says dialog "clear" "Took 2 stop lines away.")
    (check-says dialog "clear" "There are no stop lines.")
    (end-dialog dialog)))

;;; Faults

(defun check-stand-at-fault (dialog)
  (check-says dialog "go" "Fault: an index was outside its list." "found = list[place]")
  (check-lacks (check-says dialog "names" "place: usize = 4" "list: [u32; ..8] = [1, 2, 3, 4]")
               "found")
  (check-says dialog "up" "value = item_at(list, place)"))

(defun test-dialog-holds-at-a-fault ()
  (with-dialog (dialog "fault" (read-source "fault"))
    (say dialog "stop item_at")
    (check-says dialog "go" "in item_at")
    (check-says dialog "show place" "= 3")
    (check-says dialog "go" "in item_at")
    (check-stand-at-fault dialog)

    (check-says dialog "next" "fault[V0504]" "Log::info(\"start\")")
    (check-says dialog "clear" "Took")
    (check-says dialog "clear" "There are no stop lines.")
    (check-says dialog "stops" "There are no stop lines.")
    (check-says dialog "go" "Fault:")
    (check-says dialog "go" "The program ended with 1.")))

(defun drop-stand (told line)
  "The text without what is told at a stand on this line, so that only the program is left."
  (let* ((place (format nil "src/main.ves:~D in show~%~8TLog::info(\"copy {is_copy}\")~%" line))
         (names (format nil "  is_copy: bool = false~%"))
         (time "At [0-9.]+ [mu]?s(, [0-9.]+ [mu]?s after it went on)?\\.\\n"))
    (replace-matches time
                     (replace-text (replace-text told place "") names "")
                     "")))

(defun test-dialog-lets-copies-go ()
  (let ((copy (read-source "copy")))
    (with-dialog (dialog "copy" copy)
      (say dialog "stop show")

      (let* ((stand (check-says dialog "go" "copy {is_copy}"))
             (names (check-says dialog "names" "is_copy: bool = false"))
             (rest (say dialog "go"))
             (told (join-texts (list stand names rest))))
        (check-parts (drop-stand told (1+ (find-line copy "Log::info")))
                     "copy 1"
                     "copy 0"
                     "The program ended with 5.")))))

(defun test-dialog-refuses-what-it-cannot-hold ()
  (let* ((folder (make-project "other" (read-source "timer")))
         (path (join-path folder "build.ves")))
    (write-text path (replace-once (read-text path) "LinuxX86_64" "LinuxArm64"))

    (let ((outcome (run-ves (list "debug" folder))))
      (check-same "the exit code" (outcome-code outcome) 1)
      (check-parts (outcome-errors outcome) "can't hold a program for LinuxArm64"))))
