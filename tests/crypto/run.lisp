;;;; Compares the programs in programs/ with test vectors on every processor.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :groups (merge-pathnames "groups.lisp" *load-truename*))
(require :targets (merge-pathnames "runs/targets.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :answers (merge-pathnames "runs/answers.lisp" *load-truename*))

(defpackage :run
  (:use :cl :groups :targets :builds :answers)
  (:import-from :ves-base #:run-jobs #:run-driver))

(in-package :run)

(defstruct job
  title target questions)

(defun list-jobs (names targets)
  "The files of the groups load one after another, and then the questions are made side by side."
  (let* ((groups (mapcar #'find-group names))
         (questions (run-jobs (lambda (group)
                                (funcall (group-list-questions group)))
                              groups)))
    (loop for name in names
          for asked in questions
          append (loop for target in targets
                       collect (make-job :title name :target target :questions asked)))))

(defun do-job (job)
  (let ((title (job-title job))
        (target (job-target job))
        (questions (job-questions job)))
    (report-answers title
                    target
                    (length questions)
                    (list-wrong-answers (build-group title target) target questions))))

(defun main (&key words)
  (let ((jobs (list-jobs (choose-groups words) (choose-targets *all-targets*))))
    (if (every #'identity (run-jobs #'do-job jobs))
        0
        1)))

(run-driver #'main
            :about "Compares the test programs with vectors, on all processors or those in TARGETS."
            :words "the names of groups, or none for all")
