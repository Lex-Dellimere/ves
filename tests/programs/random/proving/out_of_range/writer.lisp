;;;; What the statements of one function are drawn with, the names in reach and how lines are made.

(defpackage :out-of-range-writer
  (:use :cl :ves-base/seeded-random :out-of-range-model)
  (:import-from :steps #:make-statement #:statement-work #:list-lines #:run-statements)
  (:export #:*walk-share* #:*part-share*
           #:writer #:make-writer #:writer-source #:writer-is-growing #:writer-is-maybe
           #:writer-is-in-each #:writer-changing-lists #:writer-sizes #:writer-variables
           #:writer-changed #:writer-loops
           #:bound #:make-bound #:bound-name #:bound-low #:bound-high #:list-names #:find-bound
           #:add-bound #:list-variables-in
           #:take-number #:note-changed #:find-size #:is-changing #:find-variable-type
           #:print-literal #:margin-line #:make-simple-statement #:join-statements
           #:run-statement #:write-step #:write-block))

(in-package :out-of-range-writer)

(defparameter *walk-share* 0.08d0)

(defparameter *part-share* 0.12d0)

(defstruct writer
  "The sizes and the variables are pairs of a name and its most items or its type, in the order of
the program. The loops hold the list and the counter of each walk around, the outermost first."
  source
  is-growing
  is-maybe
  is-in-each
  changing-lists
  sizes
  variables
  (name-count 0)
  (changed '())
  (loops '())
  step)

(defstruct bound
  "A name in reach with the limits of its values."
  name
  low
  high)

(defun list-names (scope)
  (mapcar #'bound-name scope))

(defun find-bound (scope name)
  (find name scope :key #'bound-name :test #'string=))

(defun add-bound (scope name low high)
  "A scope with the limits of one name set. A name that is there keeps its place."
  (let ((added (make-bound :name name :low low :high high))
        (old (find-bound scope name)))
    (if old
        (substitute added old scope)
        (append scope (list added)))))

(defun list-variables-in (writer scope)
  (loop for (name) in (writer-variables writer)
        when (find-bound scope name)
          collect name))

(defun take-number (writer)
  (incf (writer-name-count writer)))

(defun note-changed (writer name)
  "A field counts for the whole of its record."
  (pushnew (subseq name 0 (position #\. name)) (writer-changed writer) :test #'string=))

(defun find-size (writer list-name)
  (cdr (assoc list-name (writer-sizes writer) :test #'string=)))

(defun is-changing (writer list-name)
  (member list-name (writer-changing-lists writer) :test #'string=))

(defun find-variable-type (writer name)
  (cdr (assoc name (writer-variables writer) :test #'string=)))

(defun print-literal (number)
  (if (minusp number)
      (format nil "(~d)" number)
      (format nil "~d" number)))

(defun margin-line (indent control &rest arguments)
  "A line that is moved in by four blanks for each step of the indent."
  (make-line :text (format nil "~va~?" (* 4 indent) "" control arguments)))

(defun make-simple-statement (indent text work)
  (make-statement :lines (list (margin-line indent "~a" text))
                  :work work))

(defun join-statements (statements)
  (make-statement :lines (list-lines statements)
                  :work (lambda (environment) (run-statements statements environment))))

(defun run-statement (statement environment)
  (funcall (statement-work statement) environment))

(defun write-step (writer scope indent depth)
  (funcall (writer-step writer) writer scope indent depth))

(defun write-block (writer scope indent depth count)
  (join-statements (loop repeat count
                         collect (write-step writer scope indent depth))))
