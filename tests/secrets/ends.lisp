;;;; A program with secrets must do on every target what it does without the word secret.

(defpackage :ending-secrets
  (:use :cl :ves-base :ves-base/patterns :secret-linux :secret-seeds :ending-programs)
  (:export #:test-ends))

(in-package :ending-secrets)

(defparameter *plain-target* "LinuxX86_64")

(defparameter *given-words* '("0" "7" "60"))

(defun take-secrets-out (source)
  (replace-text (replace-matches "\\bsecret " source "") "declassify(" "("))

(defun list-runs (program target)
  "How the program ends and what it prints, for each word that it may get."
  (loop for word in *given-words*
        for outcome = (run-on-target program target (list word))
        collect (list (outcome-code outcome) (outcome-signal outcome) (outcome-output outcome))))

(defun find-runs (compiler folder target source)
  "The runs of a program, or as the second value what the compiler says against it."
  (let ((built (build-source compiler folder target source)))
    (if (built-program built)
        (list-runs (built-program built) target)
        (values nil (cut-text (built-messages built) 400)))))

(defun compare-with-plain-runs (compiler folder target source plain-runs)
  (multiple-value-bind (runs refusal) (find-runs compiler folder target source)
    (cond
      (refusal (format nil "~a: it does not build: ~a" target refusal))
      ((not (equal runs plain-runs))
       (format nil "~a gives ~s, and without secrets ~s" target runs plain-runs)))))

(defun judge-ends (compiler folder seed)
  (let ((source (write-ending-program seed)))
    (multiple-value-bind (plain-runs refusal)
        (find-runs compiler (join-path folder "plain") *plain-target* (take-secrets-out source))
      (if refusal
          (format nil "seed ~d does not build without secrets: ~a" seed refusal)
          (loop for target in *target-names*
                for complaint = (compare-with-plain-runs compiler
                                                         (join-path folder target)
                                                         target
                                                         source
                                                         plain-runs)
                when complaint
                  return (format nil "seed ~d, ~a" seed complaint))))))

(defun test-ends (compiler)
  (collect-complaints (lambda (folder seed) (judge-ends compiler folder seed))
                      (list-seeds 60)))
