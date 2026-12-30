;;;; Statements with statements inside them, which the reducer takes out: their text and their run.

(defpackage :changes-statements
  (:use :cl :ves-base :changes-model)
  (:export #:shelf #:make-shelf #:shelf-items
           #:statement #:make-statement #:statement-parts #:statement-work #:make-simple-statement
           #:nested #:make-nested #:nested-p #:nested-shelf
           #:state #:make-state #:state-world #:read-held #:hold-value #:add-to-total
           #:too-long #:run-shelf #:print-shelf))

(in-package :changes-statements)

(defparameter *most-steps* 20000)

(define-condition too-long (error) ()
  (:documentation "The model ran more statements than a program is worth."))

;; A list that the reducer can take items from, while the statements around it stay as they are.
(defstruct shelf
  (items '()))

;; The parts are texts and nested lists, in the order in which they print.
(defstruct statement
  parts
  work)

(defstruct nested
  depth
  shelf)

(defstruct state
  world
  (steps 0)
  (names (make-hash-table :test #'equal)))

(defun make-simple-statement (work control &rest arguments)
  "A statement without statements inside it, whose text is what format makes."
  (make-statement :parts (list (apply #'format nil control arguments))
                  :work work))

(defun read-held (state name)
  (gethash name (state-names state)))

(defun hold-value (state name value)
  (setf (gethash name (state-names state)) value))

(defun add-to-total (state value)
  (let ((world (state-world state)))
    (setf (world-total world) (mod (+ (world-total world) value) *wide*))))

(defun run-shelf (shelf state)
  "Runs the statements of the list, and signals too-long after too many of them."
  (dolist (statement (shelf-items shelf))
    (when (> (incf (state-steps state)) *most-steps*)
      (error 'too-long))

    (funcall (statement-work statement) state)))

(defun indent-text (text pad)
  (format nil "~{~a~}"
          (loop for line in (split-text text (string #\Newline))
                collect (format nil "~a~a~%" pad line))))

(defun print-nested (nested pad)
  "An empty list prints as none."
  (let* ((blanks (make-string (* 4 (nested-depth nested)) :initial-element #\Space))
         (inner-pad (concatenate 'string pad blanks))
         (body (print-shelf (nested-shelf nested) inner-pad)))
    (if (string= body "")
        (format nil "~anone~%" inner-pad)
        body)))

(defun print-statement (statement pad)
  (format nil "~{~a~}"
          (loop for part in (statement-parts statement)
                collect (if (stringp part)
                            (indent-text part pad)
                            (print-nested part pad)))))

(defun print-shelf (shelf pad)
  "The lines of the statements, each moved in by the pad."
  (format nil "~{~a~}"
          (loop for statement in (shelf-items shelf)
                collect (print-statement statement pad))))
