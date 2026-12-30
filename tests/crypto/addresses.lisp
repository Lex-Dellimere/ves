;;;; Compares the addresses of loads and stores, and the operands of divisions, over many secrets.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :groups (merge-pathnames "groups.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :targets (merge-pathnames "runs/targets.lisp" *load-truename*))
(require :traces (merge-pathnames "runs/traces.lisp" *load-truename*))
(require :secret-jobs (merge-pathnames "runs/secret_jobs.lisp" *load-truename*))
(require :listing (merge-pathnames "addresses/listing.lisp" *load-truename*))
(require :steps (merge-pathnames "addresses/steps.lisp" *load-truename*))

(defpackage :addresses
  (:use :cl :groups :builds :targets :traces :secret-jobs :listing :steps)
  (:import-from :questions #:make-probe)
  (:import-from :ves-base #:run-jobs #:run-driver #:print-line))

(in-package :addresses)

(defparameter *planted* "looked_up"
  "A program with a table and a division that a secret decides on purpose.")

(defconstant +planted-leaks+ 2)

(defun mix-steps (program target question all-watched)
  "The count of the steps of a run, and one number for all of them."
  (let ((count 0)
        (mixture (make-mixture)))
    (declare (type fixnum count))

    (follow-steps program target question all-watched
                  (lambda (place first second)
                    (declare (type (unsigned-byte 64) place first second))

                    (incf count)
                    (mix-in mixture place)
                    (mix-in mixture first)
                    (mix-in mixture second)))

    (list count (mixture-number mixture))))

(defun list-steps (program target question all-watched)
  (let ((steps '()))
    (follow-steps program target question all-watched
                  (lambda (place first second)
                    (push (list place first second) steps)))

    (nreverse steps)))

(defun find-leaks (program target one two all-watched)
  "Each instruction whose steps differ between two runs, in words."
  (let ((left (list-steps program target one all-watched))
        (right (list-steps program target two all-watched)))
    (if (equal (mapcar #'first left) (mapcar #'first right))
        (let ((places (loop for step in left
                            for other in right
                            unless (equal step other)
                              collect (first step))))
          (loop for watched in all-watched
                when (member (watched-place watched) places)
                  collect (describe-watched watched)))
        (list "the two runs take different paths"))))

(defun compare-secrets (program target secret most)
  "The count of steps, and a line for each instruction that a secret decides."
  (let* ((maker (secret-maker secret))
         (question (funcall maker 0))
         (all-watched (list-watched-of program target question))
         (steps (mix-steps program target question all-watched)))
    (values (first steps)
            (loop for filling from 1 below (min most (secret-fillings secret))
                  for other = (funcall maker filling)
                  unless (equal steps (mix-steps program target other all-watched))
                    return (find-leaks program target question other all-watched)))))

(defun do-job (job most)
  "Prints a line and gives whether the job has the leaks that it must have."
  (let ((name (secret-name (job-secret job))))
    (multiple-value-bind (count leaks)
        (compare-secrets (job-program job) (job-target job) (job-secret job) most)
      (print-line "~13A ~32A ~9D steps, ~:[the same places~;a secret decides~{ ~A~^;~}~]"
                  (job-target job) name count leaks leaks)

      (= (length leaks) (if (string= name *planted*) +planted-leaks+ 0)))))

(defun list-planted-jobs ()
  (loop with secret = (make-secret *planted*
                                   (lambda (filling)
                                     (make-probe 1 (make-filling 16 filling))))
        for (target . program) in (build-for-targets *planted* "addresses"
                                                     (choose-targets *traced-targets*))
        collect (make-job :program program :target target :secret secret)))

(defun main (&key only fillings words)
  (let ((jobs (append (list-planted-jobs)
                      (list-secret-jobs (choose-groups words) "addresses" only))))
    (if (every #'identity (run-jobs (lambda (job)
                                      (do-job job fillings))
                                    jobs
                                    :jobs +runs-at-once+))
        0
        1)))

(run-driver #'main
            :about "Checks that no secret decides an address or how long a division takes."
            :words "the names of groups, or none for all"
            :options '(("--only TEXT" :text "" "takes the functions with this text in their name")
                       ("--fillings N" :whole 6 "the most secrets for each function")))
