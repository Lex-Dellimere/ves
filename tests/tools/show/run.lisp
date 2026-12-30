;;;; Tests of ves show: how it takes names, and what it says of a function in each of its forms.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "../../running/checks" "shown" "name_checks" "ir_checks" "row_checks"
                       "stack_checks" "layout_checks" "tree_checks")

(defpackage :run-show-tests
  (:use :cl :ves-base :name-checks :ir-checks :row-checks :stack-checks :layout-checks
        :tree-checks))

(in-package :run-show-tests)

(defun name-check (check)
  (format nil "~(~A ~A~)" (package-name (symbol-package check)) check))

(defun run-check (check)
  "NIL, since what is wrong is a fault."
  (funcall check)
  nil)

(defun choose-checks (checks words)
  (if words
      (remove-if-not (lambda (check)
                       (some (lambda (word) (contains word (name-check check))) words))
                     checks)
      checks))

(defun main (&key words)
  (report-tally (check-all #'run-check
                           (choose-checks (append *name-checks* *ir-checks* *row-checks*
                                                  *stack-checks* *layout-checks* *tree-checks*)
                                          words)
                           :name #'name-check)
                "checks of ves show hold"))

(run-driver #'main
            :about "Tests ves show. VES names the compiler."
            :words "parts of the names of checks, or none for all")
