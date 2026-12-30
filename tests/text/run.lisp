;;;; Judges the texts of numbers in both directions with std::to_chars, strtod, MPFR and GMP.

;; COUNT is the numbers for each function, TARGETS the targets, FULL also writes every f32 and reads
;; it back, JOBS the programs at a time, WORK the folder that is kept and VES the compiler.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :run-text
  (:use :cl :ves-base :ves-tests))

(in-package :run-text)

(defparameter *sources* (this-folder))
(defparameter *number-kinds* '(1 2 3 4 5 6 7 8 11 12 13 14 15 16 17 18 19))
(defparameter *read-kinds* '(32 64))
(defparameter *write-kinds* '(33 64 100 101 115 116 131 145 163))

(ves-loader:load-parts "judges")

(defstruct job
  target
  words)

(defstruct verdict
  is-right
  line)

(defun make-judging-job (work target judge kind name &rest more)
  "A judge gets the program and its emulator as one word, since it runs them with a shell."
  (let ((program (format nil "~{~A ~}~A"
                         (find-emulator target)
                         (find-test-program work target name))))
    (make-job :target target
              :words (list* (join-path work (format nil "judge_~A" judge))
                            (format nil "~D" kind)
                            program
                            more))))

(defun list-jobs-of (work target count)
  (flet ((make-jobs (judge kinds amount)
           (loop for kind in kinds
                 collect (make-judging-job work target judge kind judge
                                           (format nil "~D" amount)))))
    (append (make-jobs "numbers" *number-kinds* count)
            (make-jobs "read" *read-kinds* (* count 2))
            (make-jobs "write" *write-kinds* count))))

(defun list-all-jobs (work targets count)
  (append (loop for target in targets
                append (list-jobs-of work target count))
          (when (environment-text "FULL")
            (list (make-judging-job work "LinuxX86_64" "write" 32 "write")))))

(defun is-none-wrong (line)
  (and (ves-base/patterns:find-match "(^|[^0-9])0 (blocks )?wrong" line) t))

(defun run-job (job)
  (let* ((outcome (run-program (job-words job) :join-errors t :stack :unlimited))
         (words (join-texts (split-lines (outcome-output outcome)) " | "))
         (line (format nil "~A ~A" (job-target job) words)))
    (cond ((has-succeeded outcome)
           (make-verdict :is-right (is-none-wrong line) :line line))
          (t
           (make-verdict :is-right nil
                         :line (format nil "~A, and ends with ~A"
                                       line (find-shell-code outcome)))))))

(defun read-back (reader start)
  "The count of the floats in a block that are read back wrong, or NIL if the reader fails."
  (let ((outcome (run-program (list reader "1" (format nil "~D" start) "1024") :stack :unlimited)))
    (when (has-succeeded outcome)
      (or (parse-integer (or (first (split-words (outcome-output outcome))) "") :junk-allowed t)
          0))))

(defun judge-reading-back (work)
  "Every f32 that write kind 32 has written, read back in 64 blocks."
  (let* ((reader (find-test-program work "LinuxX86_64" "read"))
         (starts (loop for start from 0 to 64512 by 1024 collect start))
         (counts (run-jobs (lambda (start) (read-back reader start)) starts))
         (is-right (and (every #'identity counts) (every #'zerop counts))))
    (make-verdict :is-right is-right
                  :line (format nil "LinuxX86_64 every f32 read back: ~A"
                                (if is-right
                                    "0 wrong"
                                    (format nil "~D blocks failed or wrong"
                                            (count-if-not (lambda (count) (eql count 0))
                                                          counts)))))))

(defun judge-proof (work)
  "Whether the proof holds. What it says is printed when it does not."
  (let ((outcome (run-program (list (join-path work "judge_proof"))
                              :join-errors t
                              :stack :unlimited)))
    (unless (has-succeeded outcome)
      (write-string (outcome-output outcome)))

    (has-succeeded outcome)))

(defun report-verdicts (verdicts)
  (let ((good (count-if #'verdict-is-right verdicts)))
    (dolist (verdict verdicts)
      (unless (verdict-is-right verdict)
        (print-line (verdict-line verdict))))

    (print-line "~D of ~D runs have 0 wrong" good (length verdicts))

    (and verdicts (= good (length verdicts)))))

(defun build-all (compiler work targets)
  (when (and (every (lambda (judge) (build-judge work judge))
                    '("numbers" "read" "write" "proof")))
    (copy-compiler compiler work)

    (loop for target in targets
          always (loop for name in '("numbers" "read" "write")
                       always (build-test-program work target name)))))

(defun main ()
  (let ((work (environment-text "WORK" (project-path "build/text_tests")))
        (targets (split-words (environment-text
                               "TARGETS"
                               "LinuxX86_64 LinuxArm64 LinuxRISCV64 LinuxRISCV32 LinuxThumb")))
        (count (parse-integer (environment-text "COUNT" "100000"))))
    (make-folder work)

    (if (not (build-all (find-compiler) work targets))
        1
        (let ((verdicts (run-jobs #'run-job (list-all-jobs work targets count))))
          (when (environment-text "FULL")
            (setf verdicts (append verdicts (list (judge-reading-back work)))))

          (let ((is-proven (judge-proof work)))
            (if (and (report-verdicts verdicts) is-proven) 0 1))))))

(run-driver #'main :about "Judges the texts of numbers in both directions.")
