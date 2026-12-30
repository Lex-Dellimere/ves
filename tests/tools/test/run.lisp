;;;; Runs ves test on small projects and compares what it prints.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "../../running/checks" "projects" "cases" "other_checks")

(defpackage :run-test-tests
  (:use :cl :ves-base :cases :other-checks))

(in-package :run-test-tests)

(defun name-check (check)
  (if (symbolp check)
      (string-downcase check)
      (name-case-run check)))

(defun run-check (check)
  "NIL, since what is wrong is a fault."
  (if (symbolp check)
      (with-work-folder (folder)
        (funcall check folder))
      (check-case-run check))

  nil)

(defun choose-checks (checks words)
  (if words
      (remove-if-not (lambda (check)
                       (some (lambda (word) (contains word (name-check check))) words))
                     checks)
      checks))

(defun main (&key words)
  (report-tally (check-all #'run-check
                           (choose-checks (append (list-case-runs) *other-checks*) words)
                           :name #'name-check)
                "cases of ves test hold"))

(run-driver #'main
            :about "Tests ves test. VES names the compiler."
            :words "parts of the names of cases, or none for all")
