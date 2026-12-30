;;;; What ves says when Linux refuses to start a program or the emulator of a board.

(defpackage :start-tests
  (:use :cl :ves-base :checks :parts :projects))

(in-package :start-tests)

(defun make-broken-emulator (name)
  "A folder with an emulator of this name that Linux can't start."
  (let ((path (join-path *work-folder* "programs" name)))
    (write-text path "no program")
    (sb-posix:chmod path #o755)

    (folder-of path)))

(defun run-without-emulator ()
  (run-program (list (find-compiler) "run" (copy-project "board"))
               :environment `(("PATH" . ,(make-broken-emulator "qemu-system-arm")))
               :input ""
               :seconds 20))

(defun run-without-programs ()
  (run-program (list (find-compiler) "run" (copy-project "board"))
               :environment '(("PATH" . "/none"))
               :input ""
               :join-errors t
               :seconds 20))

(defun test-how-to-add-an-emulator-that-is-missing ()
  (check-parts (outcome-output (run-without-programs))
               "qemu-system-arm"
               "not installed"
               "install QEMU"))

(defun test-reason-of-an-emulator-that-does-not-start ()
  (check-parts (outcome-errors (run-without-emulator))
               "The system did not start the program, since the file holds no"))
