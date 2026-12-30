;;;; Prints the tables for the debugger in a program:
;;;; sbcl --script tests/live/print_tables.lisp PROGRAM [--rows N]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-parts "debug_tables")

(defpackage :print-tables
  (:use :cl :ves-base :debug-tables))

(in-package :print-tables)

(defun print-row (row)
  (print-line "  ~(~{ ~A=~A~}~)" row))

(defun print-table (name rows most)
  (print-line "== ~(~A~) ~D" name (length rows))
  (mapc #'print-row (subseq rows 0 (min most (length rows)))))

(defun main (&key words rows)
  (loop for (name . table) in (read-tables (first words))
        do (print-table name table rows))

  0)

(run-driver #'main
            :about "Prints the names, types and lines that a program keeps for the debugger."
            :words "the program"
            :options '(("--rows N" :whole 12 "how many rows of each table")))
