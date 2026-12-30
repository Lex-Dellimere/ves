;;;; Looks for secrets in what a program leaves behind, and for ways out that the compiler allows.

(load (merge-pathnames "load.lisp" *load-truename*))

(defpackage :run-secret-tests
  (:use :cl :ves-base :secret-tests :secret-seeds)
  (:import-from :secret-linux #:keep-projects))

(in-package :run-secret-tests)

(defparameter *most-shown* 6)

(defun run-test (name compiler)
  "Prints the first finds and how much is clean, and gives the exit code."
  (multiple-value-bind (count complaints) (funcall (find-test name) compiler)
    (loop for complaint in complaints
          repeat *most-shown*
          do (print-line "FAIL ~a: ~a" name complaint))

    (print-line "~a: ~d of ~d places are clean" name (- count (length complaints)) count)

    (if (and (plusp count) (null complaints)) 0 1)))

(defun main (&key first count keep words)
  (choose-seeds first count)
  (keep-projects keep)

  (let ((compiler (find-compiler)))
    (loop for name in (or words (list-test-names))
          maximize (run-test name compiler))))

(run-driver #'main
            :about "Tests that nothing made from a secret is left. VES names the compiler."
            :options '(("--first SEED" :whole 0 "the first seed of the random programs")
                       ("--count COUNT" :whole nil "how many seeds, else as many as each needs")
                       ("--keep FOLDER" :text nil "where projects go in which something is found"))
            :words "[name of a test] ..., else all tests")
