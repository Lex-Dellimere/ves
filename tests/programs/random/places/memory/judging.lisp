;;;; Says of one program of memory whether each run prints the World that the model has.

(defpackage :memory-judging
  (:use :cl :argument-runs)
  (:import-from :random-judging #:make-verdict)
  (:import-from :memory #:write-program #:print-program #:list-wanted)
  (:export #:judge-in-folder #:judge-plan))

(in-package :memory-judging)

(defparameter *most-words* 120)

(defun judge-runs (folder platform runs)
  "Each run has to print what the model has, and end with 0 without a fault."
  (dolist (run runs (values :right ""))
    (destructuring-bind (number . output) run
      (let ((wanted (list output 0 0))
            (got (run-once folder platform (list number))))
        (unless (equal wanted got)
          (return (values :wrong (describe-runs (list number) wanted got))))))))

(defun judge-plan (plan compiler folder platform)
  "The kind of the verdict and its detail. The folder has to be prepared."
  (let ((runs (list-wanted plan)))
    (if (eq runs :too-long)
        (values :skipped "")
        (let ((message (build-program compiler folder (print-program plan))))
          (if message
              (read-compiler-words message *most-words*)
              (judge-runs folder platform runs))))))

(defun judge-in-folder (seed folder compiler platform)
  "The verdict on one program, which is built in the folder."
  (prepare-folder folder platform "Flow")

  (multiple-value-bind (kind detail)
      (judge-plan (write-program seed) compiler folder platform)
    (make-verdict :seed seed :kind kind :detail detail)))
