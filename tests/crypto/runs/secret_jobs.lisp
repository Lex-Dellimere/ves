;;;; One job for each processor and each function that takes a secret.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :targets (merge-pathnames "targets.lisp" *load-truename*))
(require :builds (merge-pathnames "builds.lisp" *load-truename*))

(defpackage :secret-jobs
  (:use :cl :groups :targets :builds)
  (:import-from :ves-base #:run-jobs #:contains)
  (:export #:*traced-targets* #:job #:make-job #:job-program #:job-target #:job-secret
           #:build-for-targets #:list-secret-jobs))

(in-package :secret-jobs)

(defparameter *traced-targets* '("LinuxThumb" "LinuxRISCV32" "LinuxRISCV64"))

(defstruct job
  program target secret)

(defun list-secrets (name only)
  (remove-if-not (lambda (secret)
                   (contains only (secret-name secret)))
                 (funcall (group-list-secrets (find-group name)))))

(defun build-for-targets (name use targets)
  "Pairs of a processor and the program of a group."
  (run-jobs (lambda (target)
              (cons target (build-group name target :use use)))
            targets))

(defun list-secret-jobs (names use only &optional (known *traced-targets*))
  "Those with the text only in the name of the function. TARGETS may name any of the known ones."
  (loop for name in names
        for secrets = (list-secrets name only)
        when secrets
          append (loop for (target . program) in (build-for-targets
                                                  name use
                                                  (choose-targets known *traced-targets*))
                       append (loop for secret in secrets
                                    collect (make-job :program program :target target
                                                      :secret secret)))))

(provide :secret-jobs)
