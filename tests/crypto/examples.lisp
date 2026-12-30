;;;; Builds the firmware in examples/crypto, runs it on emulated boards and compares its log.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :boards (merge-pathnames "runs/boards.lisp" *load-truename*))

(defpackage :examples
  (:use :cl :ves-base :builds :boards))

(in-package :examples)

(defparameter *examples* (project-path "examples/crypto"))

(defun list-examples ()
  "The names of those that say what they print."
  (loop for name in (list-folders *examples*)
        when (is-file (join-path *examples* name "expected.txt"))
          collect name))

(defun list-arguments (source)
  "More words for the machine, if the example needs any."
  (let ((path (join-path source "arguments.txt")))
    (when (is-file path)
      (split-words (read-text path)))))

(defun check-log (source program wanted)
  (let* ((board (find-board source))
         (log (run-image program wanted
                         :machine (find-machine board)
                         :more (list-arguments source))))
    (print-line "~16A ~12A ~6D bytes of flash" (base-name source) board (find-flash program))

    (unless (is-as-wanted log wanted)
      (format nil "has a wrong log:~%~A" (cut-text log 600)))))

(defun check-example (name)
  "A complaint, or nil if the example builds and its log is as wanted."
  (let ((source (join-path *examples* name)))
    (multiple-value-bind (program messages) (build-firmware source (work-path "examples" name))
      (if program
          (check-log source program (read-text (join-path source "expected.txt")))
          (format nil "does not build:~%~A" messages)))))

(defun has-shown-example ()
  "Whether the page of the library holds the program of the first example as it is."
  (contains (read-text (join-path *examples* "sealed_message/src/main.ves"))
            (read-text (project-path "stdlib/crypto/README.md"))))

(defun main (&key words)
  (let ((tally (check-all #'check-example (or words (list-examples)))))
    (if (has-shown-example)
        (count-good tally)
        (count-bad tally "the README does not hold the program sealed_message"))

    (report-tally tally "examples and pages are as wanted")))

(run-driver #'main
            :about "Runs the firmware in examples/crypto on emulated boards and compares its log."
            :words "the names of examples, or none for all")
