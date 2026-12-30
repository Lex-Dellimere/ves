;;;; Lets every encoder of the backends write, and stops when the readers don't know one.

;; The word is a folder with ves, tools and build.ves, else the project. VES is the compiler.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :run-readers
  (:use :cl :ves-base :ves-tests))

(in-package :run-readers)

(defun prepare-project (source folder)
  (dolist (name '("ves" "tools"))
    (copy-folder (join-path source name) (join-path folder name)))

  (copy-file (join-path source "build.ves") (join-path folder "build.ves"))
  (copy-file (project-path "tests/readers/main.ves") (join-path folder "tools/main.ves"))
  (make-folder (join-path folder "build")))

(defun print-first-lines (text count)
  (let ((lines (split-lines text)))
    (dolist (line (subseq lines 0 (min count (length lines))))
      (print-line line))))

(defun run-walk (folder)
  (let ((outcome (run-program (list (join-path folder "build/program"))
                              :seconds 60
                              :join-errors t
                              :stack :unlimited)))
    (write-string (outcome-output outcome))

    (find-shell-code outcome)))

(defun main (&key words)
  (with-work-folder (work)
    (prepare-project (or (first words) (project-path "")) work)

    (let ((built (run-program (list (find-compiler) work) :seconds 100 :stack :unlimited)))
      (cond ((has-succeeded built)
             (run-walk work))
            (t
             (print-first-lines (outcome-errors built)
                                (parse-integer (environment-text "LINES_SHOWN" "40")))
             1)))))

(run-driver #'main
            :about "Checks the readers of the figures against every encoder."
            :words "[folder]")
