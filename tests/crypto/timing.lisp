;;;; Runs each function with different secrets and compares the path through the program.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :groups (merge-pathnames "groups.lisp" *load-truename*))
(require :targets (merge-pathnames "runs/targets.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :symbols (merge-pathnames "runs/symbols.lisp" *load-truename*))
(require :traces (merge-pathnames "runs/traces.lisp" *load-truename*))
(require :secret-jobs (merge-pathnames "runs/secret_jobs.lisp" *load-truename*))

(defpackage :timing
  (:use :cl :groups :targets :builds :symbols :traces :secret-jobs)
  (:import-from :ves-base #:run-jobs #:run-driver #:print-line))

(in-package :timing)

(defun find-parting (program target one two)
  "The name of the function in which two runs part."
  (let* ((left (list-places program target one))
         (right (list-places program target two))
         (index (or (mismatch left right) (length left))))
    (find-function-name (read-symbols program) (aref left (max 0 (1- index))))))

(defun find-leak (program target secret)
  "The function in which the path starts to depend on the secret, or nil."
  (let* ((maker (secret-maker secret))
         (question (funcall maker 0))
         (path (find-path program target question)))
    (loop for filling from 1 below (secret-fillings secret)
          for other = (funcall maker filling)
          unless (= path (find-path program target other))
            return (find-parting program target question other))))

(defun do-job (job)
  "Prints a line and gives whether all secrets lead along one path."
  (let* ((program (job-program job))
         (target (job-target job))
         (secret (job-secret job))
         (leak (find-leak program target secret)))
    (print-line "~13A ~32A ~9D instructions, ~A"
                target
                (secret-name secret)
                (count-steps program target (funcall (secret-maker secret) 0))
                (if leak
                    (format nil "leaves the common path in ~A" leak)
                    "one path"))

    (null leak)))

(defun main (&key only words)
  (let ((jobs (list-secret-jobs (choose-groups words) "timing" only
                                (cons "LinuxArm64" *traced-targets*))))
    (cond ((null jobs)
           (print-line "no function here takes a secret, so nothing was compared")
           1)
          ((every #'identity (run-jobs #'do-job jobs :jobs +runs-at-once+)) 0)
          (t 1))))

(run-driver #'main
            :about "Compares the paths of each function for different secrets."
            :words "the names of groups, or none for all"
            :options '(("--only TEXT" :text "" "takes the functions with this text in their name")))
