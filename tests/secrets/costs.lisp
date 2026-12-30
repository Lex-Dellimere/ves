;;;; Compares two compilers: instructions for one call and bytes of code, for functions on secrets.

(load (merge-pathnames "load.lisp" *load-truename*))

(defpackage :secret-costs
  (:use :cl :ves-base :secret-linux :user-core))

(in-package :secret-costs)

(defparameter *source* "programs/costs/src/main.ves")

(defparameter *works*
  '((1 . "SHA-256 of 1024 bytes")
    (2 . "HMAC-SHA-256 of 32 bytes")
    (3 . "64 rounds on 64 words")))

(defun build-costs (compiler folder target)
  (let ((built (build-source-file compiler folder target *source*)))
    (or (built-program built)
        (error "~a does not build for ~a: ~a"
               *source* target (cut-text (built-messages built) 400)))))

(defun count-instructions (program target work calls)
  "The emulator prints a line for each instruction that it runs. The output of the program may stand
in front of it."
  (let ((count 0))
    (run-program (append (list-emulator-words target)
                         (list "-one-insn-per-tb" "-d" "exec,nochain"
                               program (format nil "~d" work) (format nil "~d" calls)))
                 :join-errors t
                 :take-line (lambda (line)
                              (when (contains "Trace " line)
                                (incf count))))

    count))

(defun count-instructions-of-a-call (program target work)
  (- (count-instructions program target work 2)
     (count-instructions program target work 1)))

(defun find-code-size (program)
  "The bytes of all that has a size in the table of symbols."
  (loop for line in (split-lines (outcome-output (run-program (list "nm" "-S" program))))
        for words = (split-words line)
        when (= (length words) 4)
          sum (parse-integer (second words) :radix 16)))

(defun compare-counts (before after)
  (format nil "~8d before, ~8d after, ~,2@f%"
          before after (/ (* 100.0 (- after before)) before)))

(defun compare-on-target (compilers target)
  "The lines for one target."
  (with-work-folder (folder)
    (let ((programs (loop for compiler in compilers
                          for name in '("before" "after")
                          collect (build-costs compiler (join-path folder name) target))))
      (cons (format nil "~a: bytes of code ~a"
                    target (apply #'compare-counts (mapcar #'find-code-size programs)))
            (loop for (work . name) in *works*
                  collect (format nil "  ~26a ~a"
                                  name
                                  (apply #'compare-counts
                                         (loop for program in programs
                                               collect (count-instructions-of-a-call
                                                        program target work)))))))))

(defun main (&key words)
  (unless (= (length words) 2)
    (error "give the compiler before and the one after"))

  (dolist (lines (run-jobs (lambda (target) (compare-on-target words target)) *target-names*))
    (dolist (line lines)
      (print-line line)))

  0)

(run-driver #'main
            :about "Counts what two compilers make of functions on secrets."
            :words "the compiler before and the one after")
