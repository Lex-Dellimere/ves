;;;; Statements of random programs, each as its lines in Ves and as work on the names of a model.

(defpackage :steps
  (:use :cl :ves-base/seeded-random :word-model :routines)
  (:export #:statement #:make-statement #:statement-lines #:statement-work
           #:list-lines #:run-statements
           #:make-fixed #:calculate #:cast-expression #:cast-value
           #:choose-weighted #:print-reactor))

(in-package :steps)

(defstruct statement
  lines
  work)

(defun list-lines (statements)
  (loop for statement in statements
        append (statement-lines statement)))

(defun run-statements (statements state)
  (dolist (statement statements)
    (funcall (statement-work statement) state)))

(defun make-fixed (number)
  (make-expression :text (if (minusp number)
                             (format nil "(~d)" number)
                             (format nil "~d" number))
                   :work (constantly number)))

(defun calculate (sign one two type)
  (cut-number (apply-operator sign one two) type))

(defun cast-expression (expression given wanted)
  (if (string= given wanted)
      expression
      (make-expression :text (format nil "wrap(~a, ~a)" (expression-text expression) wanted)
                       :work (lambda (state) (cut-number (work-out expression state) wanted)))))

(defun cast-value (value type)
  (cast-expression (read-value value) (value-type value) type))

(defun choose-weighted (source weighted-items)
  (first (choose-many source (mapcar #'car weighted-items) 1 (mapcar #'cdr weighted-items))))

(defun print-reactor (lines)
  (format nil "reactor Main {~%    on start {~%~a~%    }~%}~%"
          (indent-lines (append lines (list "Linux::exit(0)")) 2)))
