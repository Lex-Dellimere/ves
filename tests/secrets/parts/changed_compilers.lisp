;;;; Builds the compiler with changes in its source.

(defpackage :changed-compilers
  (:use :cl :ves-base)
  (:export #:make-changed-compiler))

(in-package :changed-compilers)

(defparameter *source-folders* '("ves" "tools" "core" "stdlib" "targets" "chips" "boards"))

(defparameter *seconds-of-a-build* 200)

(defun copy-sources (folder)
  (copy-file (project-path "build.ves") (join-path folder "build.ves"))

  (dolist (name *source-folders*)
    (copy-folder (project-path name) (join-path folder name))))

(defun make-change (folder path old-text new-text)
  "The old text has to stand in the file once."
  (let ((file (join-path folder path)))
    (write-text file (replace-once (read-text file) old-text new-text))))

(defun make-changed-compiler (compiler folder changes)
  "Lets the compiler build a changed one in the folder. Each change is a file, an old text and a new
one. Gives the path of the changed compiler."
  (copy-sources folder)

  (dolist (change changes)
    (apply #'make-change folder change))

  (let ((outcome (run-program (list compiler folder)
                              :seconds *seconds-of-a-build*
                              :stack :unlimited
                              :join-errors t))
        (program (join-path folder "build" "program")))
    (unless (is-file program)
      (error "the changed compiler does not build: ~a" (cut-text (outcome-output outcome) 600)))

    program))
