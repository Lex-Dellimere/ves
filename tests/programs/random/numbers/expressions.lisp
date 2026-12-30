;;;; Random programs of expressions on every type, with arguments and the output of each run.

(defpackage :expressions
  (:use :cl :expressions-nodes :expressions-model :expressions-writer)
  (:import-from :expressions-text #:print-draft)
  (:export #:*size* #:write-program #:make-seed-draft #:work-out-runs
           #:expression-program #:expression-program-draft #:expression-program-text
           #:expression-program-runs #:expression-program-skipped))

(in-package :expressions)

(defparameter *size* 1d0
  "How long the programs are, as a factor on the count of their statements.")

(defparameter *runs-of-each* 3)

;; Without runs the model has no answer, and skipped says why.
(defstruct expression-program
  draft
  text
  runs
  skipped)

(defun list-runs (draft)
  (loop for number from 1 to *runs-of-each*
        collect (run-draft draft (sample-arguments draft number))))

(defun work-out-runs (draft)
  "The runs for each set of arguments, or NIL and why there are none."
  (handler-case (values (list-runs draft) nil)
    ((or model-fault too-long missing-name) (fault)
      (values nil (princ-to-string fault)))
    (storage-condition ()
      (values nil "recursion"))))

(defun make-seed-draft (seed &optional (size *size*))
  (write-draft (make-program-writer seed size)))

(defun write-program (seed &optional (size *size*))
  (let ((draft (make-seed-draft seed size)))
    (multiple-value-bind (runs skipped) (work-out-runs draft)
      (make-expression-program :draft draft
                               :text (print-draft draft)
                               :runs runs
                               :skipped skipped))))
