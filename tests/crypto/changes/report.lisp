;;;; Prints the counts for each module, and each change that nothing stopped.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :finder (merge-pathnames "finder.lisp" *load-truename*))
(require :library (merge-pathnames "library.lisp" *load-truename*))
(require :judge (merge-pathnames "judge.lisp" *load-truename*))
(require :kept (merge-pathnames "kept.lisp" *load-truename*))

(defpackage :report
  (:use :cl :ves-base :finder :library :judge :kept)
  (:import-from :ves-base/patterns #:replace-matches)
  (:export #:report-changes))

(in-package :report)

(defconstant +most-letters+ 90)

(defparameter *columns*
  '(("types" "refused") ("proof" "unproven") ("caught" "caught") ("erased" "not erased")
    ("same" "same program") ("left" "left" "no group"))
  "The head of each column and the results that it counts.")

(defun shorten-code (code)
  (let ((joined (string-trim " " (replace-matches "\\s+" code " "))))
    (if (string= joined "")
        "nothing"
        (cut-text joined +most-letters+))))

(defun describe-survivor (planted verdict)
  (let* ((source (planted-source planted))
         (change (planted-change planted))
         (old (subseq (source-text source) (change-start change) (change-end change))))
    (format nil "~A:~D ~A [~A] ~A => ~A (~:[no program changes~;~:*~{~A~^,~}~])"
            (source-path source) (change-line change) (change-owner change) (change-kind change)
            (shorten-code old) (shorten-code (change-new change)) (verdict-reached verdict))))

(defun list-verdicts (planted-list kept)
  "Pairs of a change and its verdict, without those that are open."
  (loop for planted in planted-list
        for row = (gethash (planted-key planted) kept)
        when row
          collect (cons planted (row-verdict row))))

(defun count-results (verdicts results)
  (count-if (lambda (pair)
              (member (verdict-result (cdr pair)) results :test #'string=))
            verdicts))

(defun print-counts (name verdicts total)
  (print-line "~22A~8D~{~8D~}~8D" name (length verdicts)
              (loop for (nil . results) in *columns*
                    collect (count-results verdicts results))
              (- total (length verdicts))))

(defun list-survivors (verdicts)
  (loop for (planted . verdict) in verdicts
        when (or (has-survived verdict) (string= (verdict-result verdict) "no group"))
          collect (describe-survivor planted verdict)))

(defun count-codes (verdicts)
  "Pairs of a code of the compiler and how often it stopped a change, the most common first."
  (loop with counts = (make-hash-table :test #'equal)
        for (nil . verdict) in verdicts
        when (verdict-code verdict)
          do (incf (gethash (verdict-code verdict) counts 0))
        finally (return (sort (loop for code being the hash-keys of counts using (hash-value count)
                                    collect (list code count))
                              #'> :key #'second))))

(defun count-stopped-by-proof (verdicts)
  "How many changes only a missing proof has stopped."
  (count-if (lambda (pair)
              (and (string= (verdict-result (cdr pair)) "unproven")
                   (null (verdict-case (cdr pair)))))
            verdicts))

(defun report-changes (library sources kept)
  (print-line "~22A~8@A~{~8@A~}~8@A" "module" "planted" (mapcar #'first *columns*) "open")

  (loop for source in sources
        for planted = (list-planted library source)
        for verdicts = (list-verdicts planted kept)
        do (print-counts (source-name source) verdicts (length planted))
        append verdicts into all
        finally (print-line "~{~A~%~}codes:~{ ~{~A ~D~}~^,~}~%stopped by a proof alone: ~D"
                            (list-survivors all) (count-codes all)
                            (count-stopped-by-proof all))))

(provide :report)
