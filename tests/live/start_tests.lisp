;;;; What ves says when Linux refuses to start a program or the emulator of a board.

(defpackage :start-tests
  (:use :cl :ves-base :checks :parts :projects :service))

(in-package :start-tests)

(defun find-program (name)
  (join-path (copy-project name) "build/program"))

(defun check-refused-run (service reason)
  (let ((refusal (ask-refused service "run")))
    (check-same "the number" (read-field refusal "code") 7)
    (check-same "the sentence"
                (read-field refusal "message")
                (format nil "the system did not start the program, since ~A" reason))))

(defun call-with-open-file (function path)
  "Calls the function while a program could still write to the file."
  (with-open-file (stream path :direction :output :if-exists :append)
    (declare (ignorable stream))
    (funcall function)))

(defun test-reasons-of-a-refused-start ()
  (with-service (service)
    (ask service "build" "path" (copy-project "ticker"))

    (let ((program (find-program "ticker")))
      (call-with-open-file
       (lambda ()
         (check-refused-run service "the file is still being written"))
       program)

      (sb-posix:chmod program #o644)
      (check-refused-run service "the file is not allowed to run")

      (sb-posix:chmod program #o755)
      (write-text program "no program")
      (check-refused-run service "the file holds no program that Linux knows"))))

(defun make-broken-emulator (name)
  "A folder with an emulator of this name that Linux can't start."
  (let ((path (join-path *work-folder* "programs" name)))
    (write-text path "no program")
    (sb-posix:chmod path #o755)

    (folder-of path)))

(defun run-without-emulator (command)
  (run-program (list (find-compiler) command (copy-project "board"))
               :environment `(("PATH" . ,(make-broken-emulator "qemu-system-arm")))
               :input ""
               :seconds 20))

(defun run-without-programs (command)
  (run-program (list (find-compiler) command (copy-project "board"))
               :environment '(("PATH" . "/none"))
               :input (format nil "{\"id\":1,\"method\":\"boards\",\"params\":{}}~%")
               :join-errors t
               :seconds 20))

(defun test-how-to-add-an-emulator-that-is-missing ()
  (dolist (command '("run" "debug" "live"))
    (check-parts (outcome-output (run-without-programs command))
                 "qemu-system-arm"
                 "not installed"
                 "run ves-setup again and choose QEMU")))

(defun test-reason-of-an-emulator-that-does-not-start ()
  (loop for (command subject) in '(("run" "program") ("debug" "emulator"))
        do (check-parts (outcome-errors (run-without-emulator command))
                        (format nil "The system did not start the ~A, since the file holds no"
                                subject))))
