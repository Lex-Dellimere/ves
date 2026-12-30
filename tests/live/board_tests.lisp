;;;; Programs for boards, which ves live runs in an emulator or on a board at the cable.

(defpackage :board-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :processes :projects :service))

(in-package :board-tests)

(defun is-console (given)
  (equal (read-field given "stream") "output"))

(defun collect-console (service is-whole)
  "The text of the console, which may come in pieces, until the function finds it whole."
  (loop for text = ""
          then (join-texts (list text (read-field (await-event service "output"
                                                               :wanted #'is-console)
                                                  "text")))
        until (funcall is-whole text)
        finally (return text)))

(defun read-pace (service count)
  "The microseconds between two lines of the log, over so many of them."
  (let ((times (loop repeat (1+ count)
                     collect (read-field (await-event service "output") "time"))))
    (/ (- (first (last times)) (first times)) count)))

(defun test-board ()
  (with-service (service)
    (start-project service "board")
    (check-same "the target" (read-field (ask service "hello") "target") "FeatherF405")
    (check-same "the log of the board"
                (read-field (await-event service "output") "text")
                "click 1")

    (let ((pace (read-pace service 5)))
      (check-that (format nil "a period of 100 ms takes ~D us" (round pace))
                  (< 80000 pace 500000)))

    (ask service "input" "text" "abc")
    (check-same "the console"
                (collect-console service (lambda (text) (>= (length text) 3)))
                "abc")
    (ask service "stop")))

(defun collect-console-line (service)
  (string-right-trim '(#\Newline)
                     (collect-console service
                                      (lambda (text)
                                        (ends-with (string #\Newline) text)))))

(defun test-virt ()
  (dolist (board '("QemuVirt" "QemuVirt64"))
    (with-service (service)
      (start-project service "virt" "board" board)
      (check-same (format nil "the log of ~A" board)
                  (collect-console-line service)
                  "waits for a letter")
      (ask service "input" "text" "a")
      (check-same (format nil "the serial port of ~A" board)
                  (collect-console-line service)
                  "97 comes before 98")
      (ask service "stop"))))

(defun run-until-first-click (service)
  (ask service "run")
  (await-event service "output"
               :wanted (lambda (given)
                         (contains "click 1" (read-field given "text"))))
  (ask service "stop"))

(defun test-handles-of-an-emulator ()
  (with-service (service)
    (ask service "build" "path" (copy-project "board"))

    (let ((count (count-handles (service-id service))))
      (loop repeat 3
            do (run-until-first-click service))

      (ask service "hello")
      (check-same "the handles after three runs" (count-handles (service-id service)) count))))

(defun has-private-view ()
  "Whether a program may get its own view of /dev, which the played board needs."
  (has-succeeded (run-program '("unshare" "-Urm" "true"))))

(defun test-a-board-on-the-cable ()
  (unless (has-private-view)
    (skip-part "unshare is refused here"))

  (let ((outcome (run-program (list "sbcl" "--script"
                                    (project-path "tests/live/on_a_board.lisp")
                                    "put-on-a-mounted-drive"
                                    "live-runs-and-stops")
                              :join-errors t
                              :seconds 90)))
    (check-same (outcome-output outcome) (outcome-code outcome) 0)
    (check-parts (outcome-output outcome) "2 of 2 parts hold")))
