;;;; Tests the regular expressions and JSON. It needs cl-ppcre and com.inuoe.jzon from Quicklisp.

(load (merge-pathnames "../load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "checks" "patterns" "json")

(ves-base:run-driver #'ves-base-tests:run-checks
                     :about "Tests the regular expressions and JSON of the base."
                     :words "[part of a name]"
                     :options '(("--jobs N" :whole 2 "how many checks run at a time")))
