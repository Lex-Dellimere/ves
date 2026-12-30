;;;; Tests the float modules: run.lisp [PART...] [--count N] [--target NAME].

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "formats" "exact" "native_exact" "fixed_cases" "decimals" "cases" "bench"
                       "jobs" "parts/arithmetic" "parts/texts" "parts/ranges" "parts/library"
                       "parts/fixed" "parts/native")

(defpackage :float-tests
  (:use :cl :ves-base :float-bench))

(in-package :float-tests)

(defparameter *parts*
  '(("hard" . float-arithmetic:check-hard)
    ("unit" . float-arithmetic:check-unit)
    ("exact" . float-arithmetic:check-exact)
    ("decimal" . float-texts:check-decimals)
    ("write" . float-texts:check-writing)
    ("range" . float-ranges:check-ranges)
    ("library" . float-library:check-library)
    ("fixed" . float-fixed:check-fixed)
    ("native" . float-native:check-native)))

(defun find-part (name)
  (or (cdr (assoc name *parts* :test #'string=))
      (error "there is no part ~A, only ~{~A~^, ~}" name (mapcar #'car *parts*))))

(defun main (&key words count seed compiler source target)
  (let ((checks (mapcar #'find-part (or words (mapcar #'car *parts*)))))
    (with-work-folder (folder)
      (let ((bench (make-bench :count count
                               :seed seed
                               :compiler compiler
                               :source source
                               :target target
                               :folder folder)))
        (dolist (check checks)
          (funcall check bench))

        (report-bench bench)))))

(run-driver #'main
            :about "Tests the float modules. The part native compiles f32 and f64 for the target."
            :words "parts: hard, unit, exact, decimal, write, range, library, fixed, native"
            :options `(("--count N" :whole 1000000 "how many random cases for each job")
                       ("--seed N" :whole 0 "another number gives other random cases")
                       ("--compiler PATH" :text
                        ,(environment-text "VES" (project-path "seed" "ves")) "the compiler")
                       ("--source FOLDER" :text ,(project-path) "where the compiler's code stands")
                       ("--target NAME" ,(list-targets) "LinuxX86_64" "for the part native")))
