# Base of the test drivers

What a test driver of Ves needs in Common Lisp: it runs programs with limits, runs jobs side by
side, handles files and work folders, reads options, counts results and draws the random numbers of
Python.

## Install

Install SBCL. The base needs nothing else. Regular expressions and JSON need two libraries of
Quicklisp, which `(ql:quickload '("cl-ppcre" "com.inuoe.jzon"))` fetches once.

## Example

This is `tests/greetings/run.lisp`. Start it with `sbcl --script tests/greetings/run.lisp --count
5`.

```lisp
(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(defpackage :greetings
  (:use :cl :ves-base))

(in-package :greetings)

(defun check-greeting (number)
  (let* ((wanted (format nil "hello ~D~%" number))
         (words (list "echo" "hello" (format nil "~D" number)))
         (outcome (run-program words :seconds 10)))
    (describe-difference wanted (outcome-output outcome))))

(defun main (&key count jobs)
  (let ((numbers (loop for number below count collect number)))
    (report-tally (check-all #'check-greeting numbers :jobs jobs) "greetings are right")))

(run-driver #'main
            :about "Checks that echo greets."
            :options '(("--count N" :whole 3 "how many greetings")
                       ("--jobs N" :whole nil "how many run at a time")))
```

The [reference](reference.md) lists every function. The tests run with
`sbcl --script lisp/tests/run.lisp`. The license is that of [Ves](../LICENSE).
