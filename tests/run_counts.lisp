;;;; Counts the instructions of short expressions: run_counts.lisp [part of an expression].

;; VES is the compiler. A program reads a from memory, works out the expression and stores it. All
;; instructions of its reaction count, up to the call that ends the program.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-counts
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-counts)

(defparameter *counts*
  '(("LinuxThumb" "((a >> 20) & 0x7FF) +% 1" 9)
    ("LinuxThumb" "((a >> 3) & 0xFF) ^ 5" 9)
    ("LinuxThumb" "(a >> 12) & 0xF_FFFF" 8)
    ("LinuxThumb" "a & 0xFFFF" 8))
  "The target, the expression and the most instructions that it may take.")

(defun write-program (folder target expression)
  (write-text (join-path folder "build.ves")
              (format nil "build: Project = Project {~%    entry = \"src/main.ves\",~%~
                           ~4Ttarget = ~A,~%    proof = Flow,~%}~%"
                      target))
  (write-text (join-path folder "src/main.ves")
              (format nil "start: atomic u32 = 0x1234_5678~%last: atomic u32 = 0~%~%~
                           reactor Main {~%    on start {~%~
                           ~8Ta = Atomic::read(start)~%~
                           ~8TAtomic::write(last, ~A)~%~
                           ~8TLinux::exit(0)~%    }~%}~%"
                      expression)))

(defun read-reaction (program)
  "The lines of the function schedule up to its first call."
  (let* ((words (list "arm-none-eabi-objdump" "-d" "-M" "force-thumb" "--no-show-raw-insn" program))
         (lines (split-lines (outcome-output (run-program words))))
         (start (position-if (lambda (line) (ends-with "<schedule>:" line)) lines)))
    (loop for line in (nthcdr (1+ start) lines)
          collect line
          until (find-match "\\sbl\\s" line))))

(defun check-count (work row)
  (destructuring-bind (target expression most) row
    (let* ((folder (join-path work (format nil "~A_~D" target (position row *counts*))))
           (program (join-path folder "build/program")))
      (write-program folder target expression)
      (make-folder (join-path folder "build"))
      (run-program (list (find-compiler) folder))

      (if (is-file program)
          (let ((lines (read-reaction program)))
            (when (> (length lines) most)
              (format nil "takes ~D instructions, wanted ~D:~%~{~A~^~%~}"
                      (length lines) most lines)))
          "does not compile"))))

(defun name-row (row)
  (format nil "~A ~A" (first row) (second row)))

(defun main (&key words)
  (with-work-folder (work)
    (let ((rows (remove-if-not (lambda (row) (contains (or (first words) "") (name-row row)))
                               *counts*)))
      (report-tally (check-all (lambda (row) (check-count work row)) rows :name #'name-row)
                    "expressions take no more instructions than told"))))

(run-driver #'main
            :about "Counts the instructions of short expressions."
            :words "[part of an expression]")
