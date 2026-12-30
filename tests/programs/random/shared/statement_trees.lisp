;;;; Statements with blocks inside them, which writers print and change and reducers cut.

(defpackage :statement-trees
  (:use :cl)
  (:import-from :ves-base/texts #:split-lines)
  (:export #:statement #:make-statement #:statement-text #:statement-arms #:statement-work
           #:arm #:make-arm #:arm-title #:arm-statements
           #:list-arms #:copy-whole-statement #:print-statement #:print-arm-body))

(in-package :statement-trees)

(defstruct arm
  "A block of statements. The title is what stands before its arrow, or empty for the body of a
loop or a function."
  (title "")
  (statements '()))

(defstruct statement
  "The text may hold several lines. With arms it is one line, which opens their braces. The work
is what the statement does to the state of a model."
  text
  (arms '())
  work)

(defun list-arms (arm)
  "The arm and all inside it, each before those of its statements."
  (cons arm (loop for statement in (arm-statements arm)
                  append (loop for inner in (statement-arms statement)
                               append (list-arms inner)))))

(defun copy-whole-statement (statement)
  "A copy that shares no statement and no arm with the given one."
  (make-statement
   :text (statement-text statement)
   :work (statement-work statement)
   :arms (loop for arm in (statement-arms statement)
               collect (make-arm :title (arm-title arm)
                                 :statements (mapcar #'copy-whole-statement
                                                     (arm-statements arm))))))

(defun make-blanks (depth)
  (make-string (* 4 depth) :initial-element #\Space))

(defun print-arm-body (statements depth stream)
  "The statements of a block, or the word none for an empty one."
  (if statements
      (dolist (statement statements)
        (print-statement statement depth stream))
      (format stream "~anone~%" (make-blanks depth))))

(defun print-arm (arm depth stream)
  "One arm of a statement that stands at this depth."
  (if (string= (arm-title arm) "")
      (print-arm-body (arm-statements arm) (1+ depth) stream)
      (let ((blanks (make-blanks (1+ depth))))
        (format stream "~a~a -> {~%" blanks (arm-title arm))
        (print-arm-body (arm-statements arm) (+ depth 2) stream)
        (format stream "~a}~%" blanks))))

(defun print-statement (statement depth stream)
  (let ((blanks (make-blanks depth)))
    (if (statement-arms statement)
        (progn
          (format stream "~a~a {~%" blanks (statement-text statement))

          (dolist (arm (statement-arms statement))
            (print-arm arm depth stream))

          (format stream "~a}~%" blanks))
        (dolist (line (split-lines (statement-text statement)))
          (format stream "~a~a~%" blanks line)))))
