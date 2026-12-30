;;;; Builds the programs of tests/programs with registers reserved and finds each use of them.

;; reserved.lisp FOLDER thumb|riscv32|riscv64|arm64|x86|board [all|one] [part of a name], with
;; the compiler in VES. "all" reserves every register a program may reserve at once, "one" reserves
;; each by itself in the program dense. A reserved register may stand only in the two places that
;; keep and give back the registers of a reaction. Programs with an asm block are left out, since a
;; block may name any register and hold data.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")

(defpackage :assembly-reserved
  (:use :cl :ves-base :ves-base/patterns))

(in-package :assembly-reserved)

(ves-loader:load-parts "registers" "disassembly" "reserved_build")

(defun main (&key words)
  (destructuring-bind (folder kind &optional (how "all") (only "")) words
    (let* ((processor (find-processor kind))
           (run (make-reserved-run :processor processor
                                   :scratch (if (starts-with "/" folder)
                                                folder
                                                (join-path (sb-posix:getcwd) folder))
                                   :how how
                                   :tally (make-tally))))
      (check-programs run only))))

(run-driver #'main
            :about "Finds each use of a reserved register in the machine code."
            :words "FOLDER KIND [all|one] [part of a name]")
