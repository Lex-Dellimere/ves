;;;; Compares each line of an instruction table of ves/assembly with GNU as, at the ends of ranges.

;; instructions.lisp thumb|thumb33|riscv32|riscv64|arm64|x86 FOLDER [part of a line], with the
;; compiler in VES. Each case is one instruction in a function of its own. Where GNU as takes it,
;; the bytes must be equal. Where GNU as refuses it, the build must stop at that line. What GNU as
;; takes and Ves refuses is a gap, listed with GAPS=1.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "package" "setup" "candidates" "tables" "texts" "gnu")

(defpackage :assembly-instructions
  (:use :cl :ves-base :ves-base/patterns :ves-assembly))

(in-package :assembly-instructions)

(ves-loader:load-parts "cases" "projects" "results")

(defun main (&key words)
  (catch-giving-up
   (lambda ()
     (destructuring-bind (kind folder &optional (only "")) words
       (let* ((setup (find-setup kind))
              (table (read-table kind setup))
              (scratch (make-absolute folder)))
         (multiple-value-bind (cases without) (list-cases kind setup table only)
           (let ((results (compare-cases setup scratch cases)))
             (print-results results)
             (print-summary kind table only without results)

             (if (results-wrong results) 1 0))))))))

(run-driver #'main
            :about "Compares the instruction tables of asm blocks with GNU as."
            :words "KIND FOLDER [part of a line]")
