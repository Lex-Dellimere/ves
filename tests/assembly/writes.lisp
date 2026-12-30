;;;; Runs instructions of the tables and compares what they change with what V1204 says.

;; writes.lisp thumb|riscv32|riscv64|arm64|x86 FOLDER, with the compiler in VES. Each instruction
;; runs in a process of its own, made with GNU as, twice with other numbers in the registers and
;; once with memory that can't be written. Jumps, changes of the stack pointer, instructions of the
;; chip and addresses outside the test memory are left out.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "package" "setup" "candidates" "tables" "texts" "gnu")

(defpackage :assembly-writes
  (:use :cl :ves-base :ves-base/patterns :ves-assembly))

(in-package :assembly-writes)

(ves-loader:load-parts "machines" "runs" "said")

(defun choose-cases (kind setup machine folder)
  (let* ((chance (make-chance 11))
         (accepted (list-accepted kind setup folder chance))
         (wanted (remove-if (lambda (text) (find-match (machine-skip machine) text)) accepted))
         (shuffled (coerce (shuffle chance wanted) 'list)))
    (coerce (subseq shuffled
                    0
                    (min (length shuffled) (parse-integer (environment-text "COUNT" "900"))))
            'vector)))

(defun main (&key words)
  (catch-giving-up
   (lambda ()
     (destructuring-bind (kind folder) words
       (let* ((setup (find-setup kind))
              (machine (find-machine kind))
              (scratch (make-absolute folder)))
         (make-folder scratch)

         (let* ((cases (choose-cases kind setup machine scratch))
                (programs (loop for seed below 3
                                collect (make-program setup machine scratch cases seed)))
                (told (find-told kind setup machine scratch cases))
                (ran (run-cases kind machine programs (length cases))))
           (report-writes kind cases told ran)))))))

(run-driver #'main
            :about "Compares what instructions change with what V1204 says."
            :words "KIND FOLDER")
