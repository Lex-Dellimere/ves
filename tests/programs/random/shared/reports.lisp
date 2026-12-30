;;;; What ves report says of a project, as far as random tests read it.

(defpackage :reports
  (:use :cl :ves-base :ves-base/json)
  (:export #:read-report #:find-function-cycles #:list-shown-loops))

(in-package :reports)

(defun read-report (compiler folder)
  (parse-json (outcome-output (run-program (list compiler "report" folder "--json")
                                           :stack :unlimited
                                           :seconds 60))))

(defun list-vector (value)
  (coerce (or value #()) 'list))

(defun list-functions (report)
  (list-vector (find-json report "functions")))

(defun find-function-cycles (report name)
  "The longest time of a function in cycles, or something else than a number."
  (let ((found (find name (list-functions report)
                     :key (lambda (function) (find-json function "name"))
                     :test #'equal)))
    (when found
      (values (find-json found "cycles" "value")))))

(defun list-shown-loops (report)
  "A cons of the line and the rounds for each loop of the program, in each function that holds a
copy of it."
  (loop for function in (list-functions report)
        append (loop for figures in (list-vector (find-json function "loops"))
                     when (equal (find-json figures "file") "src/main.ves")
                       collect (cons (find-json figures "line") (find-json figures "rounds")))))
