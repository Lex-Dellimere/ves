;;;; ves run and ves listen, which show what a program on the board says.

(defpackage :speaking-tests
  (:use :cl :ves-base :checks :made-projects :serial-ports :processes :played-board :cases)
  (:shadowing-import-from :played-board #:show-port))

(in-package :speaking-tests)

(defparameter *spoken* "running for 1 s")

(defun check-order (first second text)
  (check-that (format nil "~S comes before ~S" first second)
              (< (search first text) (search second text))))

(defun has-typed (board text)
  (equalp (played-board-typed board) (encode-text text)))

(defun check-end-by-signals (command)
  (let ((number (program-id (command-program command))))
    (sb-posix:kill number sb-posix:sigint)
    (sb-posix:kill number sb-posix:sigterm)
    (check-that "the command ends"
                (await (lambda () (not (is-alive number)))))))

(defun test-run-shows-the-text ()
  (with-plain-board (board)
    (show-drive board)

    (with-command (command "run")
      (await-errors command *spoken*)
      (check-taken board (read-built-program))
      (check-order "took the program" "hello from" (command-errors command))

      (send-input (command-program command) (format nil "faster~%"))
      (check-that "the board gets what is typed"
                  (await (lambda () (has-typed board (format nil "faster~%")))))
      (check-end-by-signals command))))

(defun describe-own-board ()
  "The project of the light gets a board of its own with the chip of the Pico 2."
  (let ((settings (join-path *light* "build.ves")))
    (write-text settings (replace-once (read-text settings) "Pico2" "Rover"))
    (write-text (join-path *light* "src/boards/rover.ves")
                (format nil "module Boards::Rover {~%    use Chips::RP2350~%}~%"))))

(defun test-run-on-a-board-of-the-project ()
  (with-plain-board (board)
    (describe-own-board)
    (show-drive board)

    (with-command (command "run")
      (await-errors command *spoken*)
      (check-taken board (read-built-program))
      (check-end-by-signals command))))

(defparameter *fault-line* "fault[V0504]: this check failed at src/main.ves:6")

(defun test-run-explains-a-fault ()
  (with-plain-board (board :lines (list *fault-line*))
    (show-drive board)

    (with-command (command "run")
      (await-errors command "list"))))

(defun is-open-again (board)
  (= (read-speed (played-board-port board)) sb-posix:b115200))

(defun test-listen-waits-for-a-board-that-comes-back ()
  (with-plain-board (board)
    (show-port board)

    (with-command (command "listen")
      (await-output command *spoken*)
      (check-that "the text goes to the output alone"
                  (not (contains "running" (command-errors command))))

      (take-port-away board)
      (await-errors command "went away")
      (show-port board)
      (check-that "it opens the port again" (await (lambda () (is-open-again board))))

      (write-port (played-board-port board) (encode-text (format nil "back again~%")))
      (await-output command "back again"))))

(defun test-listen-says-that-it-waits ()
  (with-plain-board (board)
    (with-command (command "listen")
      (await-errors command "Waiting for one"))))
