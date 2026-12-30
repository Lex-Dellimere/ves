;;;; Loops whose ends have types with a rule, where ves report has to give the exact rounds.

(defpackage :loop-figures
  (:use :cl :loop-figures-walks :loop-figures-text :loop-figures-judging)
  (:import-from :routines #:make-program)
  (:export #:write-program #:judge-in-folder #:summarize))

(in-package :loop-figures)

(defun write-program (seed)
  "The wanted lines name each loop with its most rounds."
  (let ((walks (draw-walks seed)))
    (make-program :text (print-program walks)
                  :wanted (loop for walk in walks
                                collect (format nil "~a ~d" (walk-name walk) (most-rounds walk)))
                  :proof "Flow")))

(defun judge-in-folder (compiler folder seed &key &allow-other-keys)
  (judge-walk-program compiler folder (draw-walks seed)))

(defun summarize (notes)
  "The notes are conses of a verdict's kind and its loops with figures and all loops."
  (list (format nil "~d of the ~d loops have figures in the report"
                (loop for (nil . note) in notes
                      sum (if note (car note) 0))
                (loop for (nil . note) in notes
                      sum (if note (cdr note) 0)))))
