;;;; The whole stack of a program that ends on this computer, read by GDB.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :questions (merge-pathnames "../questions.lisp" *load-truename*))

(defpackage :plain-run
  (:use :cl :ves-base :questions)
  (:import-from :ves-base/patterns #:find-match)
  (:export #:read-last-stack))

(in-package :plain-run)

(defconstant +patience+ 120)
(defparameter *mark* "all is listed")

(defun send-commands (debugger &rest commands)
  (send-input debugger (format nil "~{~A~%~}" commands)))

(defun list-until-mark (debugger)
  (send-commands debugger (format nil "echo \\n~A\\n" *mark*))

  (loop for line = (read-output-line debugger :seconds +patience+)
        while line
        until (contains *mark* line)
        collect line))

(defun find-stack (lines)
  "The first and the last address of the stack among the lines about the memory of a program."
  (let ((found (loop for line in lines
                     thereis (find-match "(0x[0-9a-f]+)\\s+(0x[0-9a-f]+)\\s.*\\[stack\\]" line))))
    (unless found
      (error "GDB names no stack:~{~%~A~}" lines))

    (rest found)))

(defun read-last-stack (program question)
  "The bytes of the stack at the moment when the program is about to end."
  (with-work-folder (folder)
    (let ((sent (join-path folder "sent"))
          (kept (join-path folder "kept")))
      (write-bytes sent (pack-question question))

      (with-program (debugger (list "gdb-multiarch" "-q" "-nx" program))
        (send-commands debugger
                       "set pagination off"
                       "set confirm off"
                       "set width 0"
                       "catch syscall exit_group"
                       (format nil "run < ~A > /dev/null" sent)
                       "info proc mappings")

        (destructuring-bind (low high) (find-stack (list-until-mark debugger))
          (send-commands debugger (format nil "dump binary memory ~A ~A ~A" kept low high))
          (list-until-mark debugger)
          (send-commands debugger "kill" "quit")
          (finish-program debugger)))

      (read-bytes kept))))

(provide :plain-run)
