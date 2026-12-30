;;;; Compares whole asm blocks, with labels, literal pools and IT blocks, with GNU as.

;; blocks.lisp thumb|riscv32|riscv64|arm64|x86 SCRATCH_FOLDER, with the compiler in VES.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "package" "setup" "candidates" "tables" "texts" "gnu")

(defpackage :assembly-blocks
  (:use :cl :ves-base :ves-base/patterns :ves-assembly))

(in-package :assembly-blocks)

(ves-loader:load-parts "block_texts" "block_build")

(defun main (&key words)
  (catch-giving-up
   (lambda ()
     (destructuring-bind (kind folder) words
       (let ((target (find-block-target kind))
             (scratch (make-absolute folder))
             (tally (make-tally)))
         (loop for block in (list-blocks kind)
               for index from 0
               do (check-block kind target scratch index block tally))

         (if (and (plusp (tally-good tally)) (zerop (tally-bad tally))) 0 1))))))

(run-driver #'main
            :about "Compares whole asm blocks with what GNU as writes."
            :words "KIND FOLDER")
