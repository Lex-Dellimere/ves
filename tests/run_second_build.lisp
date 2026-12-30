;;;; Builds everything a second time with a compiler whose programs compare each name with a copy in
;;;; memory, and runs it.

;; A check that joins the values of a name wrongly gives sound code with a wrong number in it. No
;; later check sees that. The copy in memory does, since nothing is joined there.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :second-build
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :second-build)

(ves-loader:load-parts "second_build/compiler" "second_build/steps" "second_build/examples")

(defun print-result (name complaint)
  "Whether the step holds."
  (if complaint
      (print-line "FAIL ~a: ~a" name complaint)
      (print-line "~a: the same with both builds" name))

  (null complaint))

(defun check-examples (compiler second-compiler work)
  (zerop (report-tally (check-all (lambda (example)
                                    (check-example example compiler second-compiler work))
                                  (list-examples))
                       "examples say the same with both builds")))

(defun check-steps (names compiler)
  "Runs the named steps, or all of them, and says whether each holds."
  (loop for step in *steps*
        for name = (step-of-test-name step)
        when (or (null names) (member name names :test #'string=))
          collect (print-result name (run-step step compiler))))

(defun main (&key words)
  (with-work-folder (work)
    (let* ((compiler (find-compiler))
           (second-compiler (make-compiler compiler (join-path work "second") :compares t))
           (results (append (list (print-result "the compiler itself"
                                                (judge-own-bytes compiler second-compiler work)))
                            (check-steps words second-compiler)
                            (list (check-examples compiler second-compiler work)))))
      (if (every #'identity results) 0 1))))

(run-driver #'main
            :about "Runs the tests with programs that compare each name with its copy in memory."
            :words "[name of a step] ..., else all steps")
