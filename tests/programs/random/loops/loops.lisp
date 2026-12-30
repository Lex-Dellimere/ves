;;;; Random loops whose ends come from callers, against the rounds and times of ves report.

(defpackage :loops
  (:use :cl :boards :loops-terms :loops-writer :loops-judging)
  (:import-from :routines #:make-program)
  (:export #:write-program #:judge-in-folder #:summarize))

(in-package :loops)

(defun write-program (seed)
  "The wanted lines name each loop that a call reaches, with its most rounds."
  (let ((drawn (draw-loop-program seed)))
    (make-program :text (drawn-text drawn)
                  :wanted (loop for (name . rounds) in (writer-most (drawn-writer drawn))
                                collect (format nil "~a ~d" name rounds))
                  :proof "Flow"
                  :most-faults *most-faults*)))

(defun judge-in-folder (compiler folder seed &key still &allow-other-keys)
  (judge-loop-program compiler folder seed still))

(defun summarize (notes)
  "The notes are conses of a verdict's kind and its exact and all loops."
  (list (format nil "~d of the ~d loops have their exact rounds"
                (loop for (nil . note) in notes
                      sum (if note (car note) 0))
                (loop for (nil . note) in notes
                      sum (if note (cdr note) 0)))))
