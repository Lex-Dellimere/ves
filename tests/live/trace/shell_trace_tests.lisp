;;;; ves trace and ves replay on programs of this computer, as a person runs them in a shell.

(defpackage :shell-trace-tests
  (:use :cl :ves-base :ves-base/patterns :checks :made-projects :tracing))

(in-package :shell-trace-tests)

(defparameter *source* "src/main.ves")
(defparameter *same* "The same as in the trace")

(defun make-line (text)
  (format nil "~A~%" text))

(defun check-output (outcome wanted)
  (check-same "the output" (outcome-output outcome) wanted))

(defun make-project-with-text ()
  "A program that reads a line and the file a.txt."
  (let ((folder (make-project "reader" (read-source "reader"))))
    (write-project-file folder "a.txt" "abc")

    folder))

;;; What a program reads comes from the trace

(defun make-all-bytes ()
  (let ((all (loop for byte below 256 collect byte)))
    (apply #'concatenate '(vector (unsigned-byte 8)) (loop repeat 700 collect all))))

(defun read-first-error-line (outcome)
  (first (split-lines (outcome-errors outcome))))

(defun check-replay-without-files (folder first)
  (write-project-file folder "big.bin" "another content")
  (delete-path (join-path folder "made.txt"))

  (let ((again (replay-program folder)))
    (check-output again (make-line "one"))
    (check-errors again "The same as in the trace: ")
    (check-that "a replay writes no file" (not (is-file (join-path folder "made.txt"))))
    (check-same "the log" (read-first-error-line again) (read-first-error-line first))))

(defun test-files-and-words-come-from-the-trace ()
  (let ((folder (make-project "reader" (read-source "reader"))))
    (write-bytes (join-path folder "big.bin") (make-all-bytes))

    (let ((first (trace-program folder :words '("big.bin") :input (make-line "one") :code 4)))
      (check-errors first "1 ")
      (check-output first (make-line "one"))
      (check-parts (read-trace folder)
                   "words \"big.bin\""
                   "read 0 \"one\\n\""
                   "open \"big.bin\" gives"
                   "\\xff\""
                   (make-line "end 4"))
      (check-replay-without-files folder first))))

(defun test-a-changed-line-is-what-was-typed ()
  (let ((folder (make-project-with-text)))
    (trace-program folder :words '("a.txt") :input (make-line "one") :code 4)
    (change-file folder "read 0 \"one\\n\"" "read 0 \"three and more\\n\"")

    (let ((outcome (replay-program folder :code 1)))
      (check-output outcome (make-line "three and more"))
      (check-errors outcome
                    "The output differs from the trace, first at "
                    (format nil "s, line ~D:" (find-trace-line folder "write 1 "))
                    "in the trace  \"one\\n\""
                    "this time     \"three and more\\n\""))))

(defun test-a-changed-program-gets-the-same-inputs ()
  (let ((folder (make-project-with-text)))
    (trace-program folder :words '("a.txt") :input (make-line "0123456789") :code 4)
    (change-file folder "total *% 31" "total *% 33" *source*)

    (let ((outcome (replay-program folder :code 1)))
      (check-output outcome (make-line "0123456789"))
      (check-errors outcome "The output differs" "in the trace" "this time"))

    (change-file folder "total *% 33" "total *% 31" *source*)
    (check-errors (replay-program folder) *same*)

    (change-file folder "\"made.txt\"" "\"other.txt\"" *source*)
    (check-errors (replay-program folder :code 1)
                  (format nil "it asks for remove \"other.txt\", and line ~D of"
                          (find-trace-line folder "remove \"made.txt\""))
                  "has remove \"made.txt\"")))

(defun check-smaller-buffer (folder size smaller-size)
  (trace-program folder :input (make-line "0123456789") :code 4)
  (change-file folder
               (format nil "Bounded<u8, ~D>" size)
               (format nil "Bounded<u8, ~D>" smaller-size)
               *source*)

  (let ((outcome (replay-program folder)))
    (check-output outcome (make-line "0123456789"))
    (check-errors outcome *same*)))

(defun test-a-smaller-buffer-reads-on-where-it-stopped ()
  (let ((folder (make-project "smaller" (read-source "pieces"))))
    (check-smaller-buffer folder 100 4)
    (check-smaller-buffer folder 4 7)))

;;; Time comes from the trace

(defun trace-until (folder words &key (seconds 0))
  "Traces until the program has printed these words and so many seconds more, and does what Ctrl+C
does. Gives all that was printed."
  (with-program (program (list (find-compiler) "trace" folder)
                         :input ""
                         :join-errors t
                         :seconds 60)
    (let ((lines (loop for line = (read-output-line program :seconds 20)
                       unless line
                         do (error "~A never came" words)
                       collect line
                       until (contains words line))))
      (sleep seconds)
      (sb-posix:killpg (program-id program) sb-posix:sigint)

      (append lines (split-lines (outcome-output (finish-program program)))))))

(defun list-turns (lines count)
  (loop for line in lines
        when (starts-with "turn " line)
          collect line into turns
        finally (return (subseq turns 0 count))))

(defun test-a-timer-comes-again-as-it-was ()
  (let* ((folder (make-project "ticker" (read-source "ticker")))
         (lines (trace-until folder "turn 12 ")))
    (check-parts (read-trace folder) "end signal 2")
    (check-same "the turns"
                (subseq (split-lines (outcome-errors (replay-program folder))) 0 11)
                (list-turns lines 11))))

(defun write-turns (&rest turns)
  "A trace by hand in which the ticker writes these numbers, 0.1 s apart."
  (format nil "ves trace 1~%~{0.~D5 write 2 \"turn ~D after ~D\\n\"~%~}0.35 end~%"
          (loop for turn in turns
                for place from 1
                append (list place turn place))))

(defun replay-hand-trace (folder text &optional (code 0))
  (replay-program folder
                  :words (list (write-project-file folder "hand.trace" text))
                  :code code))

(defparameter *ten-minutes*
  "ves trace 1
# ten minutes of turns
600 end
")

(defun test-ten-minutes-by-hand-need-no-waiting ()
  (let* ((folder (make-project "by_hand" (read-source "ticker")))
         (outcome (replay-hand-trace folder *ten-minutes*)))
    (check-errors outcome
                  (make-line "turn 1 after 1")
                  (make-line "turn 6000 after 6000")
                  "The trace holds no output to compare")
    (check-that "it ends after ten minutes"
                (not (contains "turn 6002" (outcome-errors outcome))))

    (check-errors (replay-hand-trace folder (write-turns 1 2 3)) *same*)
    (check-errors (replay-hand-trace folder (write-turns 1 5 3) 1)
                  "The output differs"
                  "s, line 3:"
                  "in the trace  \"turn 5 after 2"
                  "this time     \"turn 2\"")))

;;; Faults

(defun find-fault-line (outcome)
  (or (find-if (lambda (line) (contains "V0504" line))
               (split-lines (outcome-errors outcome)))
      (error "no fault in ~S" (outcome-errors outcome))))

(defun test-a-fault-comes-again ()
  (let ((folder (make-project "fault" (read-source "item_faults"))))
    (check-errors (trace-program folder :input "12") "value 3")

    (let ((first (run-on-project "trace" folder :input (make-line "12345"))))
      (check-errors (run-on-project "replay" folder) (find-fault-line first)))))

(defun debug-replay (folder &rest commands)
  "What ves replay says to these commands."
  (outcome-errors (run-on-project "replay" folder
                                  :words '("--debug")
                                  :input (format nil "~{~A~%~}" commands))))

(defun test-a-replay-stops-at-lines ()
  (let ((folder (make-project "held" (read-source "item_faults"))))
    (run-on-project "trace" folder :input (make-line "12345"))
    (check-parts (debug-replay folder
                               "stop item_at" "go" "show place" "go" "go" "show place" "go" "go")
                 "place: usize = 6"
                 "Fault: an index was outside its list."
                 "place: usize = 0"
                 "value 1"
                 "The program ended with 0.")))

(defun test-a-replay-stands-at-the-end-of-its-trace ()
  (let ((folder (make-project "held_turns" (read-source "ticker"))))
    (trace-until folder "turn 5 after 5" :seconds 0.02)

    (let ((first (debug-replay folder "go" "values" "go"))
          (second (debug-replay folder "go" "values" "go")))
      (check-parts first
                   (format nil "~{~A~%~}" '("turn 5 after 5"
                                            "The trace ends here."
                                            "No reaction runs at the moment."))
                   "Main.turns: u32 = 5")
      (check-same "the second replay" second first))))

(defun read-cured-program ()
  (read-source "quiet" "(level + 1) as Level" "min([level + 1, 9])"))

(defun find-time-of-output (folder)
  "The time at which the program wrote first."
  (let ((line (find-if (lambda (line) (contains " write 2 " line))
                       (split-lines (read-trace folder)))))
    (first (split-words line))))

(defun test-a-cured-crash-ends-its-replay ()
  (let ((folder (make-project "quiet" (read-source "quiet"))))
    (check-errors (trace-program folder :code 1) "0 inputs and 16 outputs")
    (write-project-file folder *source* (read-cured-program))
    (check-errors (replay-program folder :code 1)
                  (format nil "The output differs from the trace, first at ~A s"
                          (find-time-of-output folder))
                  "this time     nothing"
                  "The program went on, and in the trace it ended with 1.")))

;;; Inputs that do not come, and calls of the system

(defun test-an-input-that-nobody-asks-for-ends-the-replay ()
  (let ((folder (make-project "deaf" (read-cured-program))))
    (check-errors (replay-hand-trace folder
                                     (format nil "ves trace 1~%0.5 read 0 \"hello\\n\"~%2.5 end~%")
                                     1)
                  (format nil "The program sleeps past the end of the trace, ~
                               and never asks for read in line 2."))))

(defun make-calling-project (number)
  "A program that makes the system call with this number."
  (make-project (format nil "call_~A" number) (read-source "calling" "NUMBER" number)))

(defun test-a-call-that-ves-does-not-know-is-named ()
  (check-errors (trace-program (make-calling-project "999") :code 1)
                (format nil "The program makes the system call 999, which ves does not know, ~
                             and a trace can't hold that.")))

(defun test-the-end-of-a-connection-is-kept ()
  (let ((folder (make-calling-project "48")))
    (trace-program folder)
    (check-parts (read-trace folder) (make-line " shutdown 77 fails 9"))
    (check-errors (replay-program folder) "The same as in the trace: 1 input")))

(defun list-socket-calls ()
  "The numbers of the system calls that the library makes for sockets."
  (let* ((text (read-text (project-path "stdlib/linux/sockets/calls.ves")))
         (start (search "socket = " text))
         (rows (subseq text start (position #\} text :start start))))
    (mapcar #'second (find-matches "= (\\d+)," rows))))

(defun test-every-call-of-the-sockets-is-known ()
  (let ((numbers (list-socket-calls)))
    (check-that "the library makes at least 11 calls" (>= (length numbers) 11))

    (dolist (number numbers)
      (let ((outcome (trace-program (make-calling-project number))))
        (check-that (format nil "ves knows the call ~A" number)
                    (not (contains "does not know" (outcome-errors outcome))))))))

(defparameter *opening*
  '("ves trace 1" "0.001 socket gives 3" "0.0011 option 3" "0.0012 bind 3" "0.0013 listen 3"))

(defun write-visit (&rest lines)
  (format nil "~{~A~%~}" (append *opening* lines)))

(defun test-lines-by-hand-leave-out-that-nothing-came ()
  (let ((folder (make-project "visited" (read-source "visited"))))
    (check-errors (replay-hand-trace folder
                                     (write-visit "0.052 accept 3 gives 4"
                                                  "0.152 read 4 \"half\""
                                                  "0.5 end"))
                  "turn 11 visitor in 0"
                  "turn 31 got 4"
                  "The trace holds no output to compare: 6 inputs")
    (check-errors (replay-hand-trace folder (write-visit "0.052 read 9 fails 9" "0.1 end") 1)
                  "never asks for read in line 6")))

;;; What is refused

(defun test-what-a-trace-cannot-hold-is-said ()
  (let ((folder (make-project "copy" (read-source "lone_copy"))))
    (check-errors (trace-program folder :code 1)
                  "The program starts a copy of itself, and a trace can't hold that.")))

(defun check-broken-trace (folder text)
  "Any end but a crash is right. The code is that of a refusal."
  (write-project-file folder "build/program.trace" text)
  (replay-program folder :code 1))

(defun test-a-broken-trace-is-no-crash ()
  (let ((folder (make-project-with-text)))
    (check-errors (replay-program folder :code 1) "There is no trace at" "ves trace makes one")
    (trace-program folder :words '("a.txt") :input (make-line "one") :code 4)

    (let ((good (read-trace folder)))
      (change-file folder "\"one\\n\"" "\"one\\q\"")
      (check-errors (replay-program folder :code 1) "Line 4 of the trace can't be read.")
      (check-errors (check-broken-trace folder (make-line "something else"))
                    "This file is no trace of ves.")
      (check-broken-trace folder (subseq good 0 (search "read 0" good))))

    (check-broken-trace folder
                        (format nil "ves trace 1~%1 read 0 \"~A\"~%2 end~%"
                                (make-string 100000 :initial-element #\x)))))
