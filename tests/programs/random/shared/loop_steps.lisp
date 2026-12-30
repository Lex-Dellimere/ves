;;;; Pieces of random functions, each with its lines and its work, and the reactor that calls them.

(defpackage :loop-steps
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:export #:statement #:make-statement #:statement-lines
           #:run-statements #:list-lines
           #:draft #:make-draft #:add-statement #:list-statements #:take-name
           #:find-grown #:grow-total
           #:choose-proof #:choose-nonzero
           #:print-logged-call #:print-whole-program))

(in-package :loop-steps)

(defstruct statement
  lines
  work)

(defstruct draft
  "A function while it is written."
  (statements '())
  (name-count 0))

(defun add-statement (draft statement)
  (push statement (draft-statements draft)))

(defun list-statements (draft)
  (reverse (draft-statements draft)))

(defun take-name (draft start)
  (format nil "~a~d" start (incf (draft-name-count draft))))

(defun list-lines (statements)
  (loop for statement in statements
        append (statement-lines statement)))

(defun run-statements (statements state)
  (dolist (statement statements)
    (funcall (statement-work statement) state)))

(defun find-grown (total factor addend)
  (cut-number (+ (* total factor) addend) "u64"))

(define-modify-macro grow-total (factor addend) find-grown
  "Multiplies a total of 64 bits, adds to it and wraps.")

(defun choose-proof (source)
  (choose-one-of source "Errors" "Errors" "Flow"))

(defun choose-nonzero (source type)
  "A number of an unsigned type above 0."
  (draw-range source 1 (1+ (find-most type))))

(defun print-logged-call (index name arguments)
  "The two lines that call a function and log what it gives."
  (list (format nil "made~d = ~a(~a)" index name arguments)
        (format nil "Log::info(\"~d {made~d}\")" index index)))

(defun print-whole-program (functions lines)
  "The functions, and a reactor that runs the lines and then ends the program."
  (format nil "zero: atomic u32 = 0~%~%~{~a~}reactor Main {~%    on start {~%~a~%    }~%}~%"
          functions
          (indent-lines (append lines (list "Linux::exit(0)")) 2)))
