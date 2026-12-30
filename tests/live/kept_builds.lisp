;;;; Builds each board program and example with its values kept, and as it is:
;;;; sbcl --script tests/live/kept_builds.lisp [part of a path ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "checks" "service")

(defpackage :kept-builds
  (:use :cl :ves-base :ves-base/json :service))

(in-package :kept-builds)

(defparameter *refused* "refused_*" "The projects of tests/boards that no compiler may build.")

(defun has-build-file (folder)
  (is-file (project-path folder "build.ves")))

(defun list-board-programs ()
  (loop for name in (list-folders (project-path "tests/boards"))
        for folder = (join-path "tests/boards" name)
        when (and (has-build-file folder) (not (match-name *refused* name)))
          collect folder))

(defun list-examples ()
  (loop for name in (list-folders (project-path "examples") :is-deep t)
        for folder = (join-path "examples" name)
        when (and (has-build-file folder) (not (contains "/build/" folder)))
          collect folder))

(defun choose-projects (words)
  (let ((projects (append (list-board-programs) (list-examples))))
    (if words
        (remove-if-not (lambda (project)
                         (some (lambda (word) (contains word project)) words))
                       projects)
        projects)))

(defun read-outcome (service folder keeps-values)
  "Builds, has errors, or why the service refuses the build."
  (let ((message (request-answer service "build" "path" folder "keeps_values" keeps-values)))
    (cond ((find-json message "error" "message"))
          ((find-json message "result" "succeeded") "builds")
          (t "has errors"))))

(defun compare-builds (project)
  "NIL when both builds end alike, or how they differ."
  (with-work-folder (folder)
    (copy-folder (project-path project) folder :except '("build"))

    (with-service (service)
      (let ((plain (read-outcome service folder nil))
            (kept (read-outcome service folder t)))
        (unless (string= plain kept)
          (format nil "~A, and with kept values it ~A" plain (cut-text kept 160)))))))

(defun main (&key words)
  (report-tally (check-all #'compare-builds (choose-projects words))
                "projects build with kept values as without"))

(run-driver #'main
            :about "Builds programs for boards with their values kept. VES names the compiler."
            :words "parts of the paths of the projects, or none for all")
