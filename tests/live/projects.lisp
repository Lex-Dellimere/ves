;;;; Copies of the projects in projects/ for a part of a test, and the compiler run on them.

(defpackage :projects
  (:use :cl :ves-base :checks :parts :service)
  (:export #:copy-project #:start-project #:run-ves #:list-made-files #:read-made-files))

(in-package :projects)

(defparameter *projects* (join-path (this-folder) "projects"))

(defun copy-project (name &key (as name))
  "The folder of a copy that this part keeps. A second call gives the same."
  (let ((folder (join-path *work-folder* as)))
    (unless (is-folder folder)
      (copy-folder (join-path *projects* name) folder))

    folder))

(defun start-project (service name &rest names-and-values)
  "Builds a copy and runs it. The names and values go to the build."
  (let ((result (apply #'ask service "build" "path" (copy-project name) names-and-values)))
    (check-same (format nil "the build of ~A" name) (read-field result "succeeded") t)
    (ask service "run")))

(defun run-ves (words &key (input "") folder)
  "Runs the compiler as a person does, and gives its outcome."
  (run-program (cons (find-compiler) words)
               :input input
               :folder folder
               :seconds 20))

(defun list-made-files (folder)
  "The names of the files that a build left in a project."
  (list-files (join-path folder "build")))

(defun read-made-files (folder)
  "Their names, each with its bytes."
  (loop for name in (list-made-files folder)
        collect (cons name (read-bytes (join-path folder "build" name)))))
