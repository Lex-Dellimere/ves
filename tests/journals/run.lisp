;;;; Cuts of power, turned bits, the report, and programs about journals that the build refuses.

;; VES=<compiler> run.lisp [count of random runs]
;; power/run.lisp and power/plant.lisp go further.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")

(defpackage :journal-checks
  (:use :cl :ves-base :ves-base/patterns))

(in-package :journal-checks)

(defparameter *home* (this-folder))

(ves-loader:load-parts "checks/shared" "checks/cuts" "checks/refused" "checks/report"
                       "checks/shapes" "checks/unit" "checks/power")

(defun main (&key words)
  (let ((count (or (first words) "3000")))
    (with-work-folder (work)
      (if (not (build-cuts work))
          1
          (let ((results (list (check-cuts work count)
                               (check-refused work)
                               (check-report work)
                               (check-shapes work)
                               (check-unit work)
                               (check-power))))
            (if (every #'identity results) 0 1))))))

(run-driver #'main
            :about "Tests journals under cuts of power, and what the build says about them."
            :words "[count of random runs]")
