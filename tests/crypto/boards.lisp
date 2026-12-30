;;;; Builds the firmware in boards/, runs it in QEMU and compares its log.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :boards (merge-pathnames "runs/boards.lisp" *load-truename*))

(defpackage :run-boards
  (:use :cl :ves-base :builds :boards))

(in-package :run-boards)

(defun check-board (name)
  "A complaint, or nil if the log is as wanted."
  (let* ((source (test-path "boards" name))
         (wanted (read-text (join-path source "expected.txt"))))
    (multiple-value-bind (program messages) (build-firmware source (work-path "boards" name))
      (if program
          (let ((log (run-image program wanted :machine (find-machine (find-board source)))))
            (print-line "~20A ~D bytes of flash" name (find-flash program))

            (unless (is-as-wanted log wanted)
              (format nil "has a wrong log:~%~A" (cut-text log 600))))
          (format nil "does not build:~%~A" messages)))))

(defun main ()
  (report-tally (check-all #'check-board (list-folders (test-path "boards")))
                "logs are as wanted"))

(run-driver #'main
            :about "Runs the firmware in boards/ and compares its log.")
