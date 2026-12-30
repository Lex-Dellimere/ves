;;;; Random programs with deadlines, measured in QEMU against the bound that the build works out.
;;;; QEMU takes the same time for each instruction, so only a time above its bound says anything.

(defpackage :deadlines
  (:use :cl :ves-base :deadlines-writer :deadlines-text :deadlines-plain :deadlines-judging
        :deadlines-summary)
  (:import-from :routines #:make-program)
  (:export #:write-program #:judge-in-folder #:summarize #:is-hollow))

(in-package :deadlines)

(defparameter *seconds-of-a-program* 2)

(defparameter *shift* 3
  "QEMU takes 2^3 nanoseconds for each instruction.")

(defun write-program (seed &key plain &allow-other-keys)
  "The program as its first build gets it. It has no wanted lines."
  (make-program :text (if plain
                          (print-plain-program (draw-plain-program seed) *seconds-of-a-program*)
                          (print-timed-program (draw-timed-program seed)))
                :wanted '()
                :proof "Flow"
                :most-faults 3))

(defun print-rows (judgement print-all)
  "Each measured deadline above its bound, or all of them."
  (dolist (row (judgement-rows judgement))
    (when (or print-all (> (row-measured row) (row-bound row)))
      (print-line "~d ~a: ~d of ~d"
                  (judgement-seed judgement)
                  (row-name row)
                  (row-measured row)
                  (row-bound row)))))

(defun try-judge (bench seed plain)
  "A fault of the judge itself makes the program broken."
  (handler-case (if plain
                    (judge-plain bench seed)
                    (judge-timed bench seed))
    (error (fault)
      (make-judgement :seed seed :what "broken" :why (format nil "~a" fault)))))

(defun describe-judgement (judgement)
  "The kind of the verdict, its detail and what the summary reads."
  (let ((word (judgement-what judgement)))
    (values (cond
              ((string= word "same") :right)
              ((string= word "refused") :refused)
              ((string= word "broken") :broken)
              (t :wrong))
            (cond
              ((string= word "same") "")
              ((string= word "refused") "V0427")
              (t (format nil "~a: ~a" word (cut-text (judgement-why judgement) 600))))
            judgement)))

(defun judge-in-folder (compiler folder seed &key plain shift seconds rows &allow-other-keys)
  (let ((judgement (try-judge (make-bench :compiler compiler
                                          :folder folder
                                          :shift (or shift *shift*)
                                          :seconds (or seconds *seconds-of-a-program*))
                              seed
                              plain)))
    (print-rows judgement rows)
    (describe-judgement judgement)))

(defun list-judgements (notes)
  "The notes are conses of a verdict's kind and its judgement, or NIL."
  (mapcar #'cdr notes))

(defun summarize (notes)
  (list-summary-lines (list-judgements notes)))

(defun is-hollow (notes)
  (is-too-thin (list-judgements notes)))
