;;;; Counts the instructions that each function takes for one more byte, or for one whole call.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :groups (merge-pathnames "groups.lisp" *load-truename*))
(require :targets (merge-pathnames "runs/targets.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :symbols (merge-pathnames "runs/symbols.lisp" *load-truename*))
(require :traces (merge-pathnames "runs/traces.lisp" *load-truename*))

(defpackage :speed
  (:use :cl :groups :targets :builds :symbols :traces)
  (:import-from :ves-base #:run-jobs #:run-driver #:print-line #:contains))

(in-package :speed)

(defparameter *known-targets* '("LinuxThumb" "LinuxRISCV32" "LinuxRISCV64" "LinuxArm64"))
(defparameter *usual-targets* '("LinuxThumb" "LinuxRISCV32"))

(defparameter *harness*
  '("read_field" "read_all" "read_input" "read_next" "answer" "write_all" "write_bytes")
  "The functions of a test program that read questions and write answers.")

(defun count-places (program target question)
  "A table with the count of runs of each instruction."
  (let ((counts (make-hash-table)))
    (follow-places program target question
                   (lambda (place)
                     (incf (the fixnum (gethash place counts 0))))
                   :is-single t)

    counts))

(defun count-work (program target question)
  "The instructions of a run without those of the harness."
  (loop with symbols = (read-symbols program)
        for place being the hash-keys of (count-places program target question)
          using (hash-value count)
        unless (member (find-function-name symbols place) *harness* :test #'string=)
          sum count))

(defun find-cost (program target measure)
  (destructuring-bind (small large) (measure-questions measure)
    (/ (- (count-work program target large) (count-work program target small))
       (measure-units measure))))

(defun build-all (name targets)
  (run-jobs (lambda (target)
              (build-group name target :use "speed"))
            targets))

(defun print-costs (measure targets programs)
  (let ((costs (run-jobs (lambda (pair)
                           (destructuring-bind (target . program) pair
                             (find-cost program target measure)))
                         (mapcar #'cons targets programs)
                         :jobs +runs-at-once+)))
    (print-line "~34A~{~12,1F~}  ~A" (measure-name measure) costs (measure-unit measure))))

(defun list-measures (name only)
  (remove-if-not (lambda (measure)
                   (contains only (measure-name measure)))
                 (funcall (group-list-speeds (find-group name)))))

(defun main (&key only words)
  (let ((targets (choose-targets *known-targets* *usual-targets*)))
    (print-line "~34A~{~12@A~}" "" (mapcar #'find-short-name targets))

    (loop for name in (choose-groups words)
          for measures = (list-measures name only)
          when measures
            do (loop with programs = (build-all name targets)
                     for measure in measures
                     do (print-costs measure targets programs)))

    0))

(run-driver #'main
            :about "Counts the instructions of each function for one more byte or one call."
            :words "the names of groups, or none for all"
            :options '(("--only TEXT" :text "" "takes the functions with this text in their name")))
