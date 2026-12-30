;;;; Starts copies of a process on each Linux target and compares how they are said to have ended.
;;;; Each program runs twice, the second time from a process that ignores SIGCHLD.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(ves-loader:load-parts "small_projects" "random/pieces" "random/program_runs")

(defpackage :ends
  (:use :cl :ves-base :small-projects)
  (:import-from :program-runs #:list-targets #:find-runner))

(in-package :ends)

(defparameter *wanted* '("exited 3" "unknown" "stopped 9" "unknown"))

(defstruct run
  target
  ignores-children)

(defun list-runs ()
  (loop for target in (list-targets)
        collect (make-run :target target :ignores-children nil)
        collect (make-run :target target :ignores-children t)))

(defun name-run (run)
  (format nil "~A~:[~;, which ignores SIGCHLD~]" (run-target run) (run-ignores-children run)))

(defun list-words (run program)
  (let ((words (append (find-runner (run-target run)) (list program))))
    (if (run-ignores-children run)
        (append (list-odd-start "no-children") words)
        words)))

(defun check-run (run)
  (with-work-folder (folder)
    (write-project folder (read-settings :target (run-target run)) (read-source "ends.ves"))

    (let ((built (run-ves (list "build" folder) :seconds 60)))
      (if (has-succeeded built)
          (let ((outcome (run-program (list-words run (find-built-program folder)) :seconds 20)))
            (describe-difference (format nil "~{~A~%~}" *wanted*) (outcome-errors outcome)))
          (join-outputs built)))))

(defun main ()
  (report-tally (check-all #'check-run (list-runs) :name #'name-run)
                "runs say how each copy ended"))

(run-driver #'main :about "Tests how the end of a process is told. VES names the compiler.")
