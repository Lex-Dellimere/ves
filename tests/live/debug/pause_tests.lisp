;;;; Ctrl+C, signals and time in ves debug, on this computer, on emulated boards and on the
;;;; simulated Pico and Pico 2.

(defpackage :pause-tests
  (:use :cl :ves-base :ves-base/patterns :checks :dialog :made-projects :parts :processes))

(in-package :pause-tests)

(defun read-number-behind (mark text)
  "The number that follows the only mark in a text."
  (let ((place (search mark text)))
    (unless place
      (error "~S does not stand in ~S" mark text))

    (parse-integer text :start (+ place (length mark)) :junk-allowed t)))

(defun measure (function)
  "How many seconds the function takes."
  (let ((start (get-internal-real-time)))
    (funcall function)
    (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

(defun test-dialog-pauses-and-keeps-the-time ()
  (with-dialog (dialog "pause" (read-source "timer"))
    (send-words dialog "go")
    (sleep 0.15)
    (interrupt (find-target dialog))
    (check-parts (read-told dialog) "No reaction runs at the moment.")

    (let ((count (read-number-behind "= " (say dialog "values"))))
      (check-that (format nil "the timer ran ~D times before the pause" count) (< 5 count 40))
      (sleep 1)

      (let ((seconds (measure (lambda ()
                                (check-says dialog "go" "The program ended with 0.")))))
        (check-that (format nil "the timer ran ~D times in ~,3F s after the pause"
                            (- 60 count) seconds)
                    (> seconds (* (- 60 count) 0.01 0.8)))))))

(defun test-dialog-names-a-signal ()
  (with-dialog (dialog "signal" (read-source "timer"))
    (send-words dialog "go")
    (sleep 0.05)
    (sb-posix:kill (find-target dialog) sb-posix:sigsegv)
    (check-parts (read-told dialog) "Held: the program used memory that is not its own")
    (check-says dialog "go" "The program stopped: the program used memory")
    (check-end-code dialog (+ 128 sb-posix:sigsegv))))

(defun test-dialog-leaves-nothing-behind ()
  (with-dialog (dialog "left" (read-source "timer"))
    (end-dialog dialog))

  (with-dialog (dialog "left" (read-source "timer"))
    (let ((target (find-target dialog)))
      (sb-posix:kill (find-debugger dialog) sb-posix:sigkill)
      (check-that "the program ends with a debugger that was killed"
                  (await (lambda () (not (is-alive target))) :seconds 1)))))

;;; Ctrl+C before the program goes holds it all the same.

(defun check-early-interrupt (dialog process)
  (interrupt process)
  (say dialog "go")
  (say dialog "names")
  (end-dialog dialog))

(defun test-dialog-holds-at-once ()
  (with-dialog (dialog "early" (read-source "counts"))
    (check-early-interrupt dialog (find-target dialog))))

(defun board-test-board-holds-at-once (board)
  (with-dialog (dialog "early" (read-source "counts") :board board)
    (check-early-interrupt dialog (find-debugger dialog))))

(defun pico-test-holds-at-once (board)
  (with-pico-dialog (dialog "early" (read-source "counts") board)
    (check-early-interrupt dialog (find-debugger dialog))))

;;; Ctrl+C at any place in a program that counts.

(defparameter *chains*
  '(("turn" "mix" "Main on every 1ms")
    ("mix" "Main on every 1ms")
    ("Main on every 1ms"))
  "The functions that can run when the program is held.")

(defconstant +wanted-stands+ 8)
(defconstant +most-tries+ 150)

(defun check-argument (dialog)
  "The function turn got its value from the name total of its caller."
  (let ((told (say dialog "show value")))
    (cond ((contains "the name has no value here" told)
           (check-says dialog "names" "no name of this function has a value here"))
          (t
           (say dialog "up")
           (check-same "the value that turn got"
                       (read-number-behind "= " told)
                       (read-number-behind "= " (say dialog "show total")))))))

(defun check-stand (dialog told)
  (check-that (format nil "the calls fit ~S" told)
              (member (list-calls dialog) *chains* :test #'equal))

  (when (contains "in turn" told)
    (check-argument dialog)))

(defun hold-somewhere (dialog process)
  "Goes on for a moment. Gives what is told when a reaction ran, or NIL."
  (send-words dialog "go")
  (sleep 0.013)
  (interrupt process)

  (let ((told (read-told dialog)))
    (unless (contains "No reaction" told)
      told)))

(defun check-many-stands (dialog process)
  (loop repeat +most-tries+
        for told = (hold-somewhere dialog process)
        when told
          do (check-stand dialog told)
        count told into stands
        until (= stands +wanted-stands+)
        finally (check-same "how often a reaction was held" stands +wanted-stands+))

  (end-dialog dialog))

(defun read-counts (rounds)
  (read-source "counts" "mix(total, 2500)" (format nil "mix(total, ~D)" rounds)))

(defun test-dialog-holds-anywhere ()
  (with-dialog (dialog "holds" (read-counts 100000))
    (check-many-stands dialog (find-target dialog))))

(defun board-test-board-holds-anywhere (board)
  (with-dialog (dialog "holds" (read-counts 25000) :board board)
    (check-many-stands dialog (find-debugger dialog))))

(defun pico-test-holds-anywhere (board)
  (with-pico-dialog (dialog "holds" (read-source "counts") board)
    (check-many-stands dialog (find-debugger dialog))))

;;; The times that are told at each stop

(defparameter *units* '(("ns" . 1) ("us" . 1000) ("ms" . 1000000) ("s" . 1000000000)))

(defun read-decimal (text)
  "The exact number that a text such as 12.5 writes."
  (let ((point (or (position #\. text) (1- (length text)))))
    (/ (parse-integer (remove #\. text))
       (expt 10 (- (length text) point 1)))))

(defun read-duration (number unit)
  (round (* (read-decimal number) (cdr (assoc unit *units* :test #'string=)))))

(defun read-moment (told)
  "The time of the stop and the time since the program went on, in nanoseconds."
  (let* ((line (first (last (split-lines told))))
         (found (match-whole "At ([\\d.]+) (\\w+), ([\\d.]+) (\\w+) after it went on\\." line)))
    (unless found
      (error "no time is told in ~S" told))

    (destructuring-bind (number unit since-number since-unit) (rest found)
      (values (read-duration number unit)
              (read-duration since-number since-unit)))))

(defun check-near (what found wanted)
  "The times are written with few digits, so they may be 1 us apart."
  (check-that (format nil "~A: ~D and ~D" what found wanted)
              (<= (abs (- found wanted)) 1000)))

(defun check-step (dialog earlier)
  "Gives the time after one step."
  (multiple-value-bind (time since) (read-moment (say dialog "next"))
    (check-that "the time goes on" (<= earlier time))
    (check-near "the time of a step" (- time earlier) since)

    time))

(defun check-own-clock (told earlier later)
  "The program tells its time, which lies between two that the debugger told."
  (let ((time (parse-integer (second (find-match "turn \\d+ at (\\d+)" told)))))
    (check-that (format nil "~D <= ~D <= ~D" earlier time later)
                (<= earlier time later))))

(defun check-round (dialog earlier most is-exact)
  "One step, a pause of the person and one round of the program. Gives the time after it."
  (let ((after (check-step dialog earlier)))
    (sleep 0.6)

    (let ((told (say dialog "go")))
      (multiple-value-bind (time since) (read-moment told)
        (check-that (format nil "the pause does not count: ~D ns" since) (< 50000000 since most))
        (check-near "the time of a round" (- time after) since)

        (when is-exact
          (check-own-clock told earlier after))

        time))))

(defun check-times (dialog clock &key (most 150000000) is-exact)
  (set-stop dialog clock "now = ")

  (loop repeat 2
        for time = (check-round dialog (read-moment (say dialog "go")) most is-exact)
          then (check-round dialog time most is-exact)))

(defun test-dialog-tells-the-time ()
  (let ((clock (read-source "clock" "Target" "Linux")))
    (with-dialog (dialog "clock" clock)
      (check-times dialog clock :most 550000000))))

(defun pico-test-tells-the-time (board)
  (let ((clock (read-source "clock" "Target" "Bare")))
    (with-pico-dialog (dialog "clock" clock board)
      (check-times dialog clock))))

(defun board-test-board-tells-the-time (board)
  (when (string= board "QemuPC")
    (skip-part "a debugger can't read the clock of a PC"))

  (let ((clock (read-source "clock" "Target" "Bare")))
    (with-dialog (dialog "clock" clock :board board)
      (check-times dialog clock :is-exact t))))
