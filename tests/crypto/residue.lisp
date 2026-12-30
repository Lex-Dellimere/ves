;;;; Searches registers and stack for secrets that a function left.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :groups (merge-pathnames "groups.lisp" *load-truename*))
(require :targets (merge-pathnames "runs/targets.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :stops (merge-pathnames "runs/stops.lisp" *load-truename*))
(require :left-traces (merge-pathnames "residue/traces.lisp" *load-truename*))

(defpackage :residue
  (:use :cl :ves-base :groups :targets :builds :left-traces)
  (:import-from :stops #:*stopped-targets*)
  (:import-from :ves-base/patterns #:find-matches))

(in-package :residue)

(defparameter *plain* "plain run")

(defparameter *known* (split-lines (read-text (test-path "inside.txt")))
  "What may stay on the stack until a reaction ends, as a name and a place.")

(defstruct job
  "place is a processor or the plain run on this computer."
  program place leftover again)

(defun mark-again (size number)
  "The second secret of a question. It differs from the first in every byte."
  (make-marked size (+ number 100)))

(defun list-declared (group)
  "The names of all functions in the library and in the program of a group."
  (loop for folder in (list (project-path "stdlib/crypto") (test-path "programs" group))
        append (loop for path in (list-files folder :pattern "*.ves" :is-deep t)
                     append (mapcar #'second
                                    (find-matches "(?m)^ *([a-z_0-9]+)(?:<[^>\\n]*>)?\\("
                                                  (read-text (join-path folder path)))))))

(defun refuse-unknown-names (group leftovers)
  "Stops when a search waits for a function that no source declares."
  (loop with declared = (list-declared group)
        for leftover in leftovers
        for unknown = (set-difference (leftover-functions leftover) declared :test #'string=)
        when unknown
          do (error "~A: no function is named~{ ~A~}" (leftover-name leftover) unknown)))

(defun build-places (group)
  "Pairs of a place and a program."
  (loop for (target . program) in (run-jobs (lambda (target)
                                              (cons target
                                                    (build-group group target :use "stops")))
                                            (choose-targets *stopped-targets*))
        when (string= target "LinuxX86_64")
          collect (cons *plain* program)
        collect (cons target program)))

(defun list-group-jobs (group only)
  (let* ((list-leftovers (group-list-leftovers (find-group group)))
         (leftovers (funcall list-leftovers #'make-marked))
         (again (funcall list-leftovers #'mark-again))
         (chosen (loop for leftover in leftovers
                       for other in again
                       when (contains only (leftover-name leftover))
                         collect (list leftover other))))
    (refuse-unknown-names group leftovers)

    (when chosen
      (loop with places = (build-places group)
            for (leftover other) in chosen
            append (loop for (place . program) in places
                         collect (make-job :program program :place place :leftover leftover
                                           :again other))))))

(defun search-job (job)
  "A line for each secret that is left."
  (if (string= (job-place job) *plain*)
      (find-left-over (job-program job) (job-leftover job))
      (compare-runs (job-program job) (job-place job) (job-leftover job) (job-again job))))

(defun stays-to-end (job lines)
  (or (and lines (string= (job-place job) *plain*))
      (some (lambda (line) (contains "at the end: " line)) lines)))

(defun do-job (job is-strict)
  "Prints what a job found and gives whether it may be so."
  (let* ((name (leftover-name (job-leftover job)))
         (place (job-place job))
         (lines (search-job job))
         (stays (stays-to-end job lines))
         (is-known (member (format nil "~A | ~A" name place) *known* :test #'string=)))
    (print-line "~32A ~13A ~A~:[~;, which is new~]~{~%    ~A~}"
                name
                place
                (cond (stays "leaves")
                      (lines "leaves inside")
                      (t "leaves nothing"))
                (and lines (not is-known))
                lines)

    (or (null lines)
        (not (or stays is-strict (not is-known))))))

(defun main (&key only strict words)
  (let ((jobs (loop for group in (choose-groups words)
                    append (list-group-jobs group only))))
    (cond ((null jobs)
           (print-line "no function here is searched for secrets")
           1)
          ((every #'identity (run-jobs (lambda (job)
                                         (do-job job strict))
                                       jobs))
           0)
          (t 1))))

(run-driver #'main
            :about "Searches registers and stack for secrets that a function left."
            :words "the names of groups, or none for all"
            :options '(("--only TEXT" :text "" "takes the functions with this text in their name")
                       ("--strict" :flag nil "refuses what inside.txt lists too")))
