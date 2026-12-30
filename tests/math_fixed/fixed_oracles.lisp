;;;; Builds the oracles for whole numbers and fixed point numbers, and asks them about a program.
(defpackage :fixed-oracles
  (:use :cl :ves-base)
  (:export #:ask-exact-judge #:ask-oracle #:build-oracles #:find-list #:list-full-functions))

(in-package :fixed-oracles)

(defparameter *here* (this-folder))
(defparameter *folder* (join-path *here* "oracle"))
(defparameter *judge-seconds* 7200)

(defun list-sources (&rest parts)
  (loop for part in parts
        append (loop for file in (list-files (join-path *folder* part) :pattern "*.c")
                     collect (join-path part file))))

(defun run-checked (&rest words)
  (let ((outcome (run-program words :folder *folder* :join-errors t)))
    (unless (has-succeeded outcome)
      (error "~A ends with ~A~%~A" (first words) (outcome-code outcome) (outcome-output outcome)))

    outcome))

(defun build-oracles (target)
  "The quick part takes the vector functions of the C library and leaves what is close to MPFR."
  (let ((quick (join-path target "quick_fixed.o")))
    (apply #'run-checked
           "gcc" "-O3" "-ffast-math" "-mavx2" "-mfma" "-I." "-r" "-nostdlib"
           "-o" quick
           (list-sources "quick"))
    (apply #'run-checked "gcc" "-O2" "-I." "-o" (join-path target "oracle_fixed")
           (append (list-sources "run" "whole" "real" "shared")
                   (list quick "-lmvec" "-lmpfr" "-lgmp" "-lm" "-lpthread")))
    (apply #'run-checked "gcc" "-O2" "-I." "-o" (join-path target "exact_judge")
           (append (list-sources "exact" "shared") (list "-lmpfr" "-lgmp"))))

  (make-folder (join-path target "lists"))
  (run-checked "sbcl" "--script" "make_lists.lisp" (join-path target "lists")))

(defun find-list (oracles name)
  "The path of a list of hard inputs. Those that take little time are made in each run."
  (let ((kept (join-path *here* "hard" (format nil "~A.txt" name))))
    (if (is-file kept)
        kept
        (join-path oracles "lists" (format nil "~A.txt" name)))))

(defun list-full-functions (oracles)
  "The names of the functions of which the oracle can take every input."
  (let ((outcome (run-program (list (join-path oracles "oracle_fixed")))))
    (loop for line in (split-lines (outcome-output outcome))
          for words = (split-words line)
          when (and (= (length words) 3) (string= (third words) "full"))
            collect (second words))))

(defun run-judge (words)
  "Whether every result is right, and what the judge said."
  (let ((outcome (run-program words :stack :unlimited :seconds *judge-seconds* :join-errors t)))
    (values (has-succeeded outcome) (outcome-output outcome))))

(defun ask-oracle (oracles name command options)
  "COMMAND holds the words that run the program."
  (run-judge (list* (join-path oracles "oracle_fixed")
                    name
                    (format nil "exec ~{~A~^ ~}" command)
                    "shown=3"
                    options)))

(defun ask-exact-judge (oracles command count)
  (run-judge (list (join-path oracles "exact_judge")
                   (format nil "~{~A~^ ~}" command)
                   (format nil "~D" count)
                   "1")))
