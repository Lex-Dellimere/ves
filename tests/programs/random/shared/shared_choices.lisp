;;;; Draws, model work and lines of Ves that the generators both, choices and walks have in common.

(defpackage :shared-choices
  (:use :cl :ves-base/seeded-random :word-model :routines)
  (:export #:*ordering-signs* #:choose-weighted #:draw-cast #:compare-expressions #:store-work
           #:make-namer #:make-growing-vector
           #:print-when #:print-block #:print-logged-call #:print-program-text))

(in-package :shared-choices)

(defparameter *ordering-signs* '("<" "<=" ">" "=="))

(defparameter *ways-to-cast*
  (list (cons "wrap" #'cut-number)
        (cons "clamp" #'hold-number)))

(defun choose-weighted (source entries)
  "Each entry is a cons of an item and its weight."
  (first (choose-many source (mapcar #'car entries) 1 (mapcar #'cdr entries))))

(defun draw-cast (source value type)
  (let ((name (value-name value)))
    (destructuring-bind (word . change) (choose source *ways-to-cast*)
      (make-expression :text (format nil "~a(~a, ~a)" word name type)
                       :work (lambda (state) (funcall change (read-name state name) type))))))

(defun compare-expressions (sign one two)
  (make-expression :text (format nil "~a ~a ~a" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (compare-numbers sign (work-out one state) (work-out two state)))))

(defun store-work (name expression)
  (lambda (state)
    (setf (gethash name state) (work-out expression state))))

(defun make-namer ()
  "The function it returns numbers words from 1, as in held1."
  (let ((used 0))
    (lambda (word)
      (format nil "~a~d" word (incf used)))))

(defun make-growing-vector (&rest items)
  (make-array (length items) :adjustable t :fill-pointer t :initial-contents items))

(defun print-when (test yes no)
  (join-lines (list (format nil "when ~a {" test)
                    (indent-lines (list (format nil "true -> ~a" yes)
                                        (format nil "false -> ~a" no))
                                  1)
                    "}")))

(defun print-block (head lines)
  (format nil "~a {~%~a~%}~%~%" head (indent-lines lines 1)))

(defun print-logged-call (index call-text)
  (list (format nil "made~d = ~a" index call-text)
        (format nil "Log::info(\"~d {made~d}\")" index index)))

(defun print-program-text (declarations lines)
  "The reactor ends the program after the last of the lines."
  (format nil "zero: atomic u32 = 0~%~%~{~a~}reactor Main {~%    on start {~%~a~%    }~%}~%"
          declarations
          (indent-lines (append lines (list "Linux::exit(0)")) 2)))
