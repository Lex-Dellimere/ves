;;;; Calls ves translate on the samples and takes its report apart.

(defpackage :translations
  (:use :cl :ves-base :ves-base/patterns :checks :parts)
  (:export #:find-sample #:place-result #:translate #:translate-only #:read-result #:build-result
           #:count-functions #:read-whole-count #:read-same-count #:check-same-answers))

(in-package :translations)

(defparameter *samples* (join-path (this-folder) "samples"))

(defun find-sample (name)
  (join-path *samples* name))

(defun place-result (&optional (name "made"))
  "A path in the work folder where nothing stands yet."
  (join-path *work-folder* name))

(defun translate (words &rest options)
  "The outcome of ves translate with these words."
  (apply #'run-program (list* (find-compiler) "translate" words) :seconds 600 options))

(defun translate-only (sample &optional (result "made"))
  "Translates a sample and compares nothing. Gives the report."
  (outcome-output (translate (list "--no-compare" (find-sample sample) (place-result result)))))

(defun read-result (path &optional (result "made"))
  (read-text (join-path (place-result result) path)))

(defun build-result ()
  (let ((outcome (run-program (list (find-compiler) "build" (place-result)) :seconds 120)))
    (unless (has-succeeded outcome)
      (error "the result does not build: ~A" (outcome-errors outcome)))))

(defun count-functions (folder)
  "A function of these samples starts at the left edge."
  (loop for name in (append (list-files folder :pattern "*.c" :is-deep t)
                            (list-files folder :pattern "*.h" :is-deep t))
        for text = (read-text (join-path folder name))
        sum (length (find-matches "(?m)^\\w[^\\n;]*\\)\\s*\\{" text))))

(defun read-counts (pattern report)
  (let ((match (find-match pattern report)))
    (unless match
      (error "the report has no such line: ~A" (cut-text report 1000)))

    (mapcar #'parse-integer (rest match))))

(defun read-whole-count (report)
  "How many functions are whole, and how many there are."
  (read-counts "(\\d+) of (\\d+) functions? translated" report))

(defun read-same-count (report)
  "How many functions give the same answers, and how many were compared."
  (read-counts "C and Ves give the same answers in (\\d+) of (\\d+) functions" report))

(defun check-same-answers (folder &key (result "made") (compared (count-functions folder)))
  "Every function of the folder is whole, and those that are compared give the same answers."
  (let* ((outcome (translate (list folder (place-result result))))
         (report (outcome-output outcome))
         (functions (count-functions folder)))
    (check-that (format nil "both sides give the same answers: ~A" (cut-text report 1000))
                (not (contains "DIFFERENT" report)))
    (check-that "the report names no gap" (not (contains "gap" report)))
    (check-same "the exit code" (outcome-code outcome) 0)
    (check-same "whole functions" (read-whole-count report) (list functions functions))
    (check-same "the same answers" (read-same-count report) (list compared compared))))
