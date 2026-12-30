;;;; Programs for a board that the project itself describes, which is known by its chip.

(defpackage :own-board-tests
  (:use :cl :ves-base :checks :projects :service))

(in-package :own-board-tests)

(defparameter *rover*
  "module Boards::Rover {
    use Chips::CHIP

    console: USART = usart3 $ {
        public
        pins pb10, pb11
    }
}
")

(defun write-own-board (&key (chip "STM32F405"))
  "The folder of the project board, for a board of its own with this chip."
  (let* ((folder (copy-project "board" :as "own_board"))
         (settings (join-path folder "build.ves")))
    (write-text settings (replace-once (read-text settings) "FeatherF405" "Rover"))
    (write-text (join-path folder "src/boards/rover.ves") (replace-once *rover* "CHIP" chip))

    folder))

(defun test-board-of-the-project-runs-in-the-emulator ()
  (with-service (service)
    (check-that "the build"
                (read-field (ask service "build" "path" (write-own-board)) "succeeded"))
    (ask service "run")
    (check-same "the target" (read-field (ask service "hello") "target") "Rover")
    (check-same "the log of the board"
                (read-field (await-event service "output") "text")
                "click 1")
    (ask service "stop")))

(defun test-debugger-holds-a-board-of-the-project ()
  (let ((outcome (run-ves (list "debug" (write-own-board)) :input (format nil "quit~%"))))
    (check-same "the exit code" (outcome-code outcome) 0)
    (check-that "it holds the program"
                (not (contains "can't hold" (outcome-errors outcome))))))
