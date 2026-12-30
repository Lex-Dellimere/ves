;;;; Functions that take functions and end early, and what a call of one does to its caller's names.

(defpackage :early-ends-keepers
  (:use :cl :word-model :routines)
  (:import-from :loop-steps #:statement #:run-statements)
  (:export #:keeper #:make-keeper #:keeper-name #:keeper-changes #:keeper-items
           #:keeper-functions #:keeper-result #:keeper-statements #:keeper-ending
           #:end-with #:run-body #:make-keeper-call))

(in-package :early-ends-keepers)

(defstruct keeper
  "The changes are its change parameters, the items its plain ones, all as values with a type."
  name
  changes
  items
  functions
  result
  statements
  ending)

(defun end-with (state result)
  "The work of ret: leaves the function that has this state."
  (throw state result))

(defun run-body (statements ending state)
  (catch state
    (run-statements statements state)
    (work-out ending state)))

(defun make-inner-state (keeper state changed-names items functions)
  (let ((inner (make-hash-table :test #'equal)))
    (loop for change in (keeper-changes keeper)
          for name in changed-names
          do (setf (gethash (value-name change) inner) (read-name state name)))

    (loop for item in (keeper-items keeper)
          for expression in items
          do (setf (gethash (value-name item) inner) (work-out expression state)))

    (loop for parameter in (keeper-functions keeper)
          for function in functions
          do (setf (gethash (value-name parameter) inner) (funcall function state)))

    inner))

(defun give-back-changes (keeper inner state changed-names)
  (loop for change in (keeper-changes keeper)
        for name in changed-names
        do (setf (gethash name state) (read-name inner (value-name change)))))

(defun make-keeper-call (keeper changed-names items functions)
  "The work of a call. Each function is given as one that takes the state and gives what to call."
  (lambda (state)
    (let* ((inner (make-inner-state keeper state changed-names items functions))
           (result (run-body (keeper-statements keeper) (keeper-ending keeper) inner)))
      (give-back-changes keeper inner state changed-names)

      result)))
