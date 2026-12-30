;;;; Runs several test drivers at once and prints what each has to say in one piece.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :builds (merge-pathnames "builds.lisp" *load-truename*))

(defpackage :scripts
  (:use :cl :ves-base)
  (:import-from :builds #:test-path #:work-path)
  (:export #:run-scripts))

(in-package :scripts)

(defun run-script (name words)
  "Prints the output of a driver of tests/crypto and gives whether it ended well. Drivers that run
at once would overwrite the programs of each other, so each has a work folder of its own."
  (let ((outcome (run-program (list* "sbcl" "--script" (test-path (format nil "~A.lisp" name))
                                     words)
                              :environment (list (cons "WORK" (work-path name)))
                              :join-errors t)))
    (print-line "== ~A~%~A" name (string-right-trim '(#\Newline) (outcome-output outcome)))

    (has-succeeded outcome)))

(defun run-scripts (scripts &key (jobs (length scripts)))
  "Each script is a list of a name and the words for it. Gives the exit code."
  (if (every #'identity (run-jobs (lambda (script)
                                    (run-script (first script) (rest script)))
                                  scripts
                                  :jobs jobs))
      0
      1))

(provide :scripts)
