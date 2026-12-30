;;;; ves trace and ves replay on the simulated Pico and Pico 2.

(defpackage :board-trace-tests
  (:use :cl :ves-base :checks :connections :dialog :made-projects :parts :processes :projects
        :tracing))

(in-package :board-trace-tests)

(defparameter *source* "src/main.ves")
(defparameter *at-its-time* ", each at its time")

(defparameter *one-press* '("0.8 drive 14 low" "0.81 drive 14 high"))
(defparameter *two-presses* (append *one-press* '("0.9 drive 14 low" "0.91 drive 14 high")))
(defparameter *three-presses* (append *two-presses* '("1.0 drive 14 low" "1.01 drive 14 high")))

(defun write-lines (lines)
  (format nil "~{~A~%~}" lines))

(defun make-pico-project (name text &optional (board "Pico2"))
  (make-project name text :build (read-pico-build board)))

(defun copy-board-program (name)
  "A copy of a program of tests/boards."
  (copy-folder (project-path "tests/boards" name) (join-path *work-folder* name)
               :except '("build")))

(defun change-source (folder old new)
  (change-file folder old new *source*))

(defun write-trace (folder &rest lines)
  "A trace by hand. Gives its path."
  (write-project-file folder "hand.trace" (write-lines (cons "ves trace 1" lines))))

(defun read-last-line (folder)
  (first (last (split-lines (read-trace folder)))))

(defun trace-presses (name &optional (board "Pico2"))
  "The button is pressed twice in 1.2 s."
  (let ((folder (make-pico-project name (read-source "button") board)))
    (values folder
            (trace-on-board folder :words '("1200ms") :inputs (write-lines *two-presses*)))))

;;; A button

(defparameter *own-lines*
  '(("Pico" " clear RESETS.RESET 0x120~%" " set WATCHDOG.TICK 0x20c~%")
    ("Pico2" " clear RESETS.RESET 0x240~%" " set TICKS.TIMER0_CTRL 0x1~%"))
  "Registers that only one of the chips has, or whose bits lie elsewhere on the other one.")

(defun check-own-lines (folder board)
  (apply #'check-parts
         (read-trace folder)
         (mapcar (lambda (line) (format nil line))
                 (rest (assoc board *own-lines* :test #'string=)))))

(defun check-press-events (folder board)
  (check-same "what the board sent"
              (list-trace-events folder "send")
              '("send USB \"press 1 limit 10\\n\"" "send USB \"press 2 limit 20\\n\""))
  (check-same "what the button did"
              (list-trace-events folder "drive")
              '("drive 14 low" "drive 14 high" "drive 14 low" "drive 14 high"))
  (check-same "what the light did"
              (last (list-trace-events folder "pin") 4)
              '("pin 25 low" "pin 25 high" "pin 25 low" "pin 25 high"))
  (check-parts (read-trace folder)
               (format nil " set SIO.GPIO_OUT_XOR 0x2000000~%")
               (format nil " read XOSC.STATUS 0x80001000~%"))
  (check-own-lines folder board)
  (check-that "the trace names its board"
              (starts-with (format nil "ves trace 1~%board ~A~%" board) (read-trace folder)))
  (check-that "the trace ends as it should" (ends-with " end" (read-last-line folder))))

(defun pico-test-a-press-of-a-button-comes-again (board)
  (multiple-value-bind (folder outcome) (trace-presses "press" board)
    (check-parts (outcome-output outcome)
                 (format nil "press 1 limit 10~%")
                 (format nil "press 2 limit 20~%"))
    (check-errors outcome "4 inputs and " " in 1.2000" " s, kept in build/program.trace")
    (check-press-events folder board)
    (check-errors (replay-on-board folder)
                  "The same as in the trace: 4 inputs and "
                  *at-its-time*)))

(defun make-own-board-project (name text)
  "A project whose board is a Rover of its own, with the chip of the Pico 2 and nothing else."
  (let ((folder (make-pico-project name text)))
    (change-file folder "Pico2" "Rover" "build.ves")
    (write-project-file folder
                        "src/boards/rover.ves"
                        (format nil "module Boards::Rover {~%    use Chips::RP2350~%}~%"))

    folder))

(defun test-a-board-of-the-project-is-traced ()
  (let ((folder (make-own-board-project "rover" (read-source "hello" "1s" "100ms"))))
    (check-errors (trace-on-board folder :words '("1200ms")) "kept in build/program.trace")
    (check-parts (read-trace folder) (format nil "board Rover~%"))
    (check-errors (replay-on-board folder) "The same as in the trace: " *at-its-time*)))

(defun test-another-program-is-told-apart ()
  (let ((folder (trace-presses "other")))
    (change-source folder "[10, 20]" "[10, 21]")
    (check-errors (replay-on-board folder :code 1)
                  "The output differs from the trace, first at 1."
                  ", line "
                  (format nil "  in the trace  send USB \"press 2 limit 20\\n\"~%")
                  (format nil "  this time     send USB \"press 2 limit 21\\n\"~%"))

    (change-source folder "[10, 21]" "[10, 20]")
    (change-source folder "GPIO::toggle(lamp)" "GPIO::high(lamp)")
    (check-errors (replay-on-board folder :code 1)
                  (format nil "  in the trace  pin 25 low~%  this time     nothing~%"))))

(defparameter *slower-turn*
  "        for _ in 1..200 {
            presses = presses +| 0
        }

        GPIO::toggle(lamp)")

(defun test-a-slower-program-is-the-same ()
  (let ((folder (make-pico-project "slower" (read-source "button"))))
    (trace-on-board folder :words '("1200ms") :inputs (write-lines *one-press*))
    (change-source folder "        GPIO::toggle(lamp)" *slower-turn*)
    (check-errors (replay-on-board folder)
                  "The same as in the trace: 2 inputs"
                  ", each within 0.0000")))

(defun check-debugger-at-fault (folder)
  (check-errors (replay-on-board folder
                                 :words '("--debug")
                                 :input (write-lines '("stop 17 when presses == 1"
                                                       "go" "show presses" "go" "go" "end")))
                "Fault: an index was outside its list."
                "limit = limits[presses]"
                "presses: usize = 1"
                "The trace ends here."))

(defun pico-test-the-debugger-stands-at-the-fault (board)
  (let ((folder (make-pico-project "fault" (read-source "button") board)))
    (check-parts (outcome-output (trace-on-board folder
                                                 :words '("1200ms")
                                                 :inputs (write-lines *three-presses*)))
                 "a check failed at 0x")
    (check-debugger-at-fault folder)

    (change-source folder "limits[presses]" "limits[presses % 2]")
    (check-errors (replay-on-board folder :code 1)
                  "in the trace  send USB \"a check failed at 0x"
                  "this time     send USB \"press 3 limit 10\\n\"")))

(defun pico-test-a-reset-does-not-end-the-trace (board)
  (let ((folder (make-project "reset"
                              (read-source "button")
                              :build (read-pico-build
                                      board
                                      "limit = 3, within = 1s, then = Exit"
                                      "limit = 0, within = 1s, then = ResetBoard")))
        (reset "restart \"the watchdog resets the chip\""))
    (trace-on-board folder
                    :words '("1600ms")
                    :inputs (write-lines (append *three-presses* '("1.4 drive 14 low"))))
    (check-same "the resets" (list-trace-events folder "restart") (list reset))
    (check-that "the light goes on after the reset"
                (member "pin 25 high"
                        (member reset (list-trace-events folder "restart" "pin") :test #'string=)
                        :test #'string=))
    (check-errors (replay-on-board folder) "The same as in the trace: 7 inputs")))

;;; Serial ports

(defun test-lines-by-hand-reach-usb ()
  (let* ((folder (copy-board-program "pico2_usb_listens_first"))
         (path (write-project-file folder
                                   "hand.trace"
                                   (format nil "ves trace 1~%# two letters~%~
                                                0.5 receive USB \"hi\" ~%~%1.0 end ")))
         (outcome (replay-on-board folder :words (list path))))
    (check-parts (outcome-output outcome) (format nil "got 104~%got 105~%"))
    (check-errors outcome "The trace holds no output to compare: 1 input and ")))

(defparameter *abc* "0.2 receive UART0 \"abc\"")
(defparameter *slow-abc* (list "0 speed UART0 19200" *abc*))
(defparameter *abc-events*
  '("send UART0 \"ready\\n\"" "receive UART0 \"abc\"" "send UART0 \"abc.\""))

(defun trace-letters (folder lines &optional (code 0))
  (trace-on-board folder :words '("300ms") :inputs (write-lines lines) :code code))

(defun test-lines-by-hand-reach-a-serial-port ()
  (let ((folder (copy-board-program "pico2_uart_interrupt")))
    (trace-letters folder (list *abc*))
    (check-same "what went over the port"
                (list-trace-events folder "receive" "send")
                *abc-events*)))

(defun check-replay-of-letters (folder)
  (check-errors (replay-on-board folder) "The same as in the trace: 2 inputs" *at-its-time*))

(defun test-a-port-runs-at-another-speed ()
  (let ((folder (copy-board-program "pico2_uart_interrupt")))
    (change-source folder "115_200" "19_200")
    (check-errors (trace-letters folder (list *abc*) 1)
                  "UART0 runs at 19200 baud and the other end at 115200")
    (trace-letters folder *slow-abc*)
    (check-same "what went over the port"
                (list-trace-events folder "speed" "receive" "send")
                (cons "speed UART0 19200" *abc-events*))
    (check-replay-of-letters folder)

    (check-errors (trace-letters folder
                                 (list "0 speed UART0 19200" "0.1 speed UART0 9600" *abc*)
                                 1)
                  "the other end at 9600")))

(defun test-a-port-runs-with-another-form ()
  (let ((folder (copy-board-program "pico2_uart_interrupt")))
    (change-source folder
                   "UART::start(port, clock, 115_200)"
                   (format nil "UART::start_with(port, clock, 19_200, ~
                                UART::Form { parity = Even, stop_bits = 1 })"))
    (check-errors (trace-letters folder *slow-abc* 1) "the other end waits for 0x70")
    (trace-letters folder (list "0 speed UART0 19200 8E1" *abc*))
    (check-that "the board answers"
                (member "send UART0 \"abc.\"" (list-trace-events folder "send") :test #'string=))
    (check-replay-of-letters folder)))

(defun make-crashing-program (folder)
  "It crashes again and again, and the watchdog resets the board."
  (let* ((build (read-project-file folder "build.ves"))
         (start (search "faults = " build))
         (end (1+ (position #\} build :start start))))
    (write-project-file folder
                        "build.ves"
                        (replace-text (join-texts (list (subseq build 0 start)
                                                        "faults = Restart { limit = 0, "
                                                        "within = 1s, then = ResetBoard }"
                                                        (subseq build end)))
                                      "proof = Errors"
                                      "proof = Flow"))
    (change-source folder "115_200" "19_200")
    (append-text (join-path folder *source*) (read-source "crash"))))

(defun test-a-speed-outlives-a-reset ()
  (let ((folder (copy-board-program "pico2_uart_interrupt")))
    (make-crashing-program folder)
    (trace-on-board folder :words '("250ms") :inputs (write-lines '("0 speed UART0 19200")))

    (let* ((events (list-trace-events folder "restart" "send"))
           (starts (count "send UART0 \"ready\\n\"" events :test #'string=))
           (resets (count "restart \"the watchdog resets the chip\"" events :test #'string=)))
      (check-same "a start after each reset" starts (1+ resets))
      (check-that "at least one reset" (> starts 1)))))

;;; A meter that answers in bytes without lines

(defun make-answer (turn)
  (format nil "send UART0 \"\\x01\\x03\\n\\x0~D\"" turn))

(defun read-send-times (folder)
  "The times of the answers in seconds, as exact numbers."
  (loop for line in (split-lines (read-trace folder))
        when (contains " send " line)
          collect (let* ((*read-default-float-format* 'double-float)
                         (*read-eval* nil))
                    (rational (read-from-string (first (split-words line)))))))

(defun check-meter-replay (folder &rest words)
  (check-errors (replay-on-board folder :words words) "The same as in the trace: 0 inputs"))

(defun halve-answer (folder time)
  "The trace with the second answer in two parts, the second one 10 ms later."
  (replace-text (read-trace folder)
                (make-answer 2)
                (format nil "send UART0 \"\\x01\\x03\"~%~,9F send UART0 \"\\x0a\\x02\""
                        (coerce (+ time 1/100) 'double-float))))

(defun join-answers (folder)
  "The trace with the third answer in the line of the second."
  (let* ((third (make-answer 3))
         (joined (join-texts (list "send UART0 \"\\x01\\x03\\n\\x02" (subseq third 12)))))
    (write-lines (loop for line in (split-lines (read-trace folder))
                       unless (ends-with third line)
                         collect (replace-text line (make-answer 2) joined)))))

(defun trace-meter (name)
  (let ((folder (make-pico-project name (read-source "meter"))))
    (trace-on-board folder :words '("230ms"))

    folder))

(defun test-answers-without-lines-stand-apart ()
  (let* ((folder (trace-meter "meter"))
         (times (read-send-times folder)))
    (check-same "the answers"
                (list-trace-events folder "send")
                (loop for turn from 1 to 4
                      collect (make-answer turn)))
    (check-that "they come 50 ms apart"
                (loop for (time later) on times
                      while later
                      always (< 49/1000 (- later time) 51/1000)))
    (check-errors (replay-on-board folder) *at-its-time*)
    (check-meter-replay folder)
    (check-meter-replay folder
                        (write-project-file folder
                                            "halves.trace"
                                            (halve-answer folder (second times))))
    (check-meter-replay folder
                        (write-project-file folder "whole.trace" (join-answers folder)))))

(defparameter *early-end*
  "
        when turn {
            3 -> Bare::exit(0)
            _ -> none
        }

        _ = UART::send(port, 0x0A)")

(defun test-another-answer-is-told-apart ()
  (let ((folder (trace-meter "other_meter")))
    (change-source folder "port, turn)" "port, turn & 0xFD)")
    (check-errors (replay-on-board folder :code 1)
                  (format nil "  in the trace  ~A~%" (make-answer 2))
                  (format nil "  this time     send UART0 \"\\x01\\x03\\n\\0\"~%"))

    (change-source folder "port, turn & 0xFD)" "port, turn)")
    (change-source folder "        _ = UART::send(port, 0x0A)" *early-end*)
    (check-errors (replay-on-board folder :code 1)
                  (format nil "  in the trace  ~A~%" (make-answer 3))
                  (format nil "  this time     send UART0 \"\\x01\\x03\"~%"))))

;;; Buses

(defun check-changed-bus (folder old new was is)
  (change-source folder old new)
  (check-errors (replay-on-board folder :code 1)
                (format nil "in the trace  ~A" was)
                (format nil "this time     ~A" is))
  (change-source folder new old))

(defun test-buses-and-pulses-are-compared ()
  (let ((folder (copy-board-program "pico2_buses")))
    (trace-on-board folder :words '("300ms") :inputs (write-lines '("0.0 voltage 27 0.825")))
    (check-parts (read-trace folder)
                 "send USB \"adc 1024\\n\""
                 (format nil " set SPI0.SSPDR 0xa5~%")
                 " pulse 2 ")
    (check-errors (replay-on-board folder) "The same as in the trace: 1 input")
    (check-changed-bus folder
                       "card, 0x5A" "card, 0x5B"
                       (format nil "set SPI0.SSPDR 0x5a~%")
                       (format nil "set SPI0.SSPDR 0x5b~%"))
    (check-changed-bus folder
                       "light.compare = 250" "light.compare = 500"
                       "pulse 2 "
                       "pulse 2 ")))

;;; Ends

(defun test-a-chip-that-stops-ends-the-trace ()
  (let ((folder (make-pico-project "stop" (read-source "button")))
        (reason "\"a byte comes while the receiver of UART0 is off\""))
    (check-errors (trace-on-board folder
                                  :words '("1200ms")
                                  :inputs (write-lines '("0.5 receive UART0 \"a\""))
                                  :code 1)
                  (format nil "At the end the chip stopped: ~A" reason))
    (check-that "the trace says why it ended"
                (ends-with (format nil " end ~A" reason) (read-last-line folder)))
    (check-errors (replay-on-board folder) "The same as in the trace: 1 input")

    (change-file folder "receive UART0 \"a\"" "drive 14 high")
    (check-errors (replay-on-board folder :code 1)
                  (format nil "In the trace the chip stopped: ~A" reason)
                  "This time the chip went on.")))

(defun test-keys-end-a-trace ()
  (let ((folder (make-pico-project "keys" (read-source "button"))))
    (with-board-server (folder)
      (with-program (program (list (find-compiler) "trace" folder (find-server-path folder))
                             :input ""
                             :seconds 60)
        (check-that "the trace begins"
                    (await (lambda () (is-file (join-path folder "build/program.trace")))
                           :seconds 30))
        (sleep 0.5)
        (interrupt (program-id program))

        (let ((outcome (finish-program program)))
          (check-same "the exit code" (outcome-code outcome) 0)
          (check-same "the output" (outcome-output outcome) "")
          (check-errors outcome "0 inputs and " "kept in build/program.trace"))))

    (check-that "the trace ends as it should" (ends-with " end" (read-last-line folder)))))

(defun check-server-at-port (folder port)
  (with-program (server (list-server-words (find-program-file folder) (princ-to-string port))
                        :input ""
                        :seconds 60)
    (check-that "the server is ready"
                (starts-with "ready" (or (read-output-line server :seconds 30) "")))
    (leave-server port)
    (check-that "the server ends with its client"
                (await (lambda () (not (is-alive (program-id server))))))))

(defun test-a-server-takes-its-port-again ()
  (let ((folder (make-pico-project "port" (read-source "button")))
        (port (find-free-port)))
    (check-that "the build" (has-succeeded (run-ves (list "build" folder))))

    (loop repeat 2
          do (check-server-at-port folder port))))

;;; What is refused

(defun test-wrong-words-are-said ()
  (let ((folder (make-pico-project "words" (read-source "button"))))
    (check-errors (run-ves (list "trace" folder)) "A board needs a server for the protocol of GDB.")
    (check-errors (run-ves (list "trace" folder (find-server-path folder) "soon"))
                  "The time behind the server is written as 2s or 500ms.")
    (check-errors (run-ves (list "replay" folder (find-server-path folder)))
                  "There is no trace at ")))

(defun test-wrong-lines-are-said ()
  (let ((folder (make-pico-project "lines" (read-source "button"))))
    (flet ((check-refused (path words)
             (check-errors (replay-on-board folder :words (list path) :code 1) words)))
      (check-refused (write-trace folder "0.1 drive 14 low")
                     "The trace has no line with end")
      (check-refused (write-trace folder "0.1 drive 14 low" "0.2 drive 99 low" "1 end")
                     "Line 3 of the trace can't")
      (check-refused (write-trace folder "0.1 send USB hello" "1 end")
                     "Line 2 of the trace can't")
      (check-refused (write-project-file folder
                                         "hand.trace"
                                         (write-lines '("0.1 drive 14 low" "1 end")))
                     "This file is no trace of ves."))))

(defun test-wrong-inputs-of-the-server-are-said ()
  (let* ((folder (make-pico-project "inputs" (read-source "button")))
         (inputs (write-project-file folder
                                     "wrong.lines"
                                     (write-lines '("0.1 drive 14 low" "0.2 voltage 27 9")))))
    (check-that "the build" (has-succeeded (run-ves (list "build" folder))))
    (check-errors (run-program (append (list-server-words (find-program-file folder) "0")
                                       (list inputs))
                               :seconds 30)
                  "line 2 of "
                  "wrong.lines can't be read")))

(defun test-a-server-that-cannot-trace-is-named ()
  (let* ((folder (make-pico-project "server" (read-source "button")))
         (path (find-server-path folder)))
    (with-plain-server (path)
      (let ((outcome (run-ves (list "trace" folder path "1s"))))
        (check-same "the exit code" (outcome-code outcome) 1)
        (check-errors outcome "This server can't trace a program." "programs on Linux")))))
