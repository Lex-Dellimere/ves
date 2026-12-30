;;;; Programs that the simulated chip runs from the drive, with ves run at their cable.

(defpackage :true-program-tests
  (:use :cl :ves-base :checks :made-projects :played-board :simulated-program :cases))

(in-package :true-program-tests)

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
