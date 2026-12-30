;;;; Writes the operator programs: each operator on edge values, and what exact integers give.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(defpackage :operators
  (:use :cl :ves-base))

(ves-loader:load-parts "integers" "forms" "program" "pairs" "divisions" "constants")

(in-package :operators)

(defun main ()
  (let ((programs (folder-of (this-folder))))
    (dolist (integer-type *integer-types* 0)
      (write-pairs programs integer-type)
      (write-divisions programs integer-type)
      (write-constants programs integer-type))))

(run-driver #'main :about "Writes the programs of the operators and their expected output.")
