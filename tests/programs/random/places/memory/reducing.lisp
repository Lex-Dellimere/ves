;;;; Cuts a program of memory that fails down, by dropping functions and statements.

(defpackage :memory-reducing
  (:use :cl :ves-base :statement-trees :memory-model)
  (:import-from :argument-runs #:prepare-folder)
  (:import-from :memory #:write-program #:print-functions)
  (:import-from :memory-judging #:judge-plan)
  (:export #:cut-down))

(in-package :memory-reducing)

;; What a cut is judged with, and how the whole program failed.
(defstruct trial
  plan
  compiler
  folder
  platform
  kind
  detail)

(defun judge-trial (trial)
  (judge-plan (trial-plan trial)
              (trial-compiler trial)
              (trial-folder trial)
              (trial-platform trial)))

(defun is-still-failing (trial)
  "A refused program has to be refused with the same code."
  (multiple-value-bind (kind detail) (judge-trial trial)
    (and (eq kind (trial-kind trial))
         (or (not (eq kind :refused))
             (string= (cut-text detail 5) (cut-text (trial-detail trial) 5))))))

(defun remove-place (place list)
  (append (subseq list 0 place) (nthcdr (1+ place) list)))

(defun cut-list (trial read-list write-list)
  "Drops each item without which the program fails in the same way, the last one first. True when
one went."
  (let ((changed nil))
    (loop for place from (1- (length (funcall read-list))) downto 0
          do (let ((before (funcall read-list)))
               (funcall write-list (remove-place place before))

               (if (is-still-failing trial)
                   (setf changed t)
                   (funcall write-list before))))

    changed))

(defun cut-arm (trial arm)
  (cut-list trial
            (lambda () (arm-statements arm))
            (lambda (statements) (setf (arm-statements arm) statements))))

(defun cut-functions (trial)
  (let ((plan (trial-plan trial)))
    (cut-list trial
              (lambda () (plan-functions plan))
              (lambda (functions) (setf (plan-functions plan) functions)))))

(defun cut-pass (trial)
  "One round over the functions and then over all blocks of those that were there before it."
  (let* ((arms (loop for step-function in (plan-functions (trial-plan trial))
                     append (list-arms (plan-function-body step-function))))
         (changed (cut-functions trial)))
    (dolist (arm arms changed)
      (when (cut-arm trial arm)
        (setf changed t)))))

(defun print-verdict (kind detail)
  (format t "~a ~a~%"
          (case kind
            (:right "same")
            (:wrong "different")
            (t (string-downcase kind)))
          detail))

(defun cut-trial (trial)
  (loop while (cut-pass trial))

  (print-functions (trial-plan trial) *standard-output*)

  (multiple-value-bind (kind detail) (judge-trial trial)
    (print-verdict kind detail)))

(defun cut-down (seed &key compiler platform keep)
  "Prints the small program of a seed that is wrong, broken or refused. Gives 0."
  (declare (ignore keep))

  (with-work-folder (folder)
    (prepare-folder folder platform "Flow")
    (format t "=== ~d~%" seed)

    (let ((trial (make-trial :plan (write-program seed)
                             :compiler compiler
                             :folder folder
                             :platform platform)))
      (multiple-value-bind (kind detail) (judge-trial trial)
        (print-verdict kind detail)

        (when (member kind '(:wrong :broken :refused))
          (setf (trial-kind trial) kind)
          (setf (trial-detail trial) detail)
          (cut-trial trial)))))

  0)
