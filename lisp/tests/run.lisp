;;;; Tests the base with the base itself: run.lisp [part of a name] [--jobs N].

(load (merge-pathnames "../load.lisp" *load-truename*))

(ves-loader:load-parts "checks" "programs" "streams" "endings" "jobs" "files" "texts" "options"
                       "drivers" "chance" "loading")

(ves-base:run-driver #'ves-base-tests:run-checks
                     :about "Tests the base of the test drivers."
                     :words "[part of a name]"
                     :options '(("--jobs N" :whole 2 "how many checks run at a time")))
