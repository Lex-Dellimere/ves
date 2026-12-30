;;;; Compares jumps and addresses at the ends of their reach with GNU as.

;; places.lisp thumb|riscv32|riscv64|arm64|x86 FOLDER, with the compiler in VES. Each case holds
;; one instruction and a label as far away as it reaches, or one step further. At the end of the
;; reach the bytes must be those of GNU as. One step further the build must stop, or choose a longer
;; form as GNU as does.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "package" "setup" "candidates" "tables" "texts" "gnu")

(defpackage :assembly-places
  (:use :cl :ves-base :ves-base/patterns :ves-assembly))

(in-package :assembly-places)

(ves-loader:load-parts "reaches" "distances")

(defun main (&key words)
  (catch-giving-up
   (lambda ()
     (destructuring-bind (kind folder) words
       (let ((setup (find-setup kind))
             (scratch (make-absolute folder))
             (tally (make-tally)))
         (check-reaches kind setup scratch tally)

         (format t "~A: ~D of ~D jumps and addresses at the ends of their reach are right~%"
                 kind (tally-good tally) (+ (tally-good tally) (tally-bad tally)))

         (if (and (plusp (tally-good tally)) (zerop (tally-bad tally))) 0 1))))))

(run-driver #'main
            :about "Compares jumps and addresses at the ends of their reach with GNU as."
            :words "KIND FOLDER")
