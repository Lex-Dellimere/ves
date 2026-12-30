;;;; Judges the modules of Random with GMP, MPFR and a second author's streams.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-parts "bench" "parts")

(defpackage :random-tests
  (:use :cl :ves-base :random-bench :random-parts))

(in-package :random-tests)

(defstruct random-test
  part
  name
  target)

(defun choose-parts (names)
  (let ((parts (list-parts)))
    (dolist (name names)
      (unless (find name parts :key #'part-name :test #'string=)
        (error "there is no part ~a. The parts are~{ ~a~}" name (mapcar #'part-name parts))))

    (if names
        (remove-if-not (lambda (part) (member (part-name part) names :test #'string=)) parts)
        parts)))

(defun list-tests (parts target-names)
  (loop for part in parts
        append (loop for name in (part-tests part)
                     append (loop for target in (if (part-runs-everywhere part)
                                                    target-names
                                                    (list *host*))
                                  collect (make-random-test :part part
                                                            :name name
                                                            :target target)))))

(defun judge-test (bench test)
  "NIL when the test holds, else what is wrong."
  (handler-case
      (progn
        (funcall (part-judge (random-test-part test))
                 bench
                 (random-test-name test)
                 (random-test-target test))
        nil)
    (failure (failure)
      (substitute #\/ #\Newline (princ-to-string failure)))))

(defun name-test (test seed)
  (format nil "random ~a ~a ~a seed ~d:"
          (part-name (random-test-part test)) (random-test-name test) (random-test-target test)
          seed))

(defun draw-seed ()
  (random (expt 2 32) (make-random-state t)))

(defun main (&key words target count seed jobs)
  (with-work-folder (folder)
    (let* ((chosen-seed (or seed (draw-seed)))
           (tests (list-tests (choose-parts words) (or target *target-names*)))
           (bench (open-bench folder
                              :compiler (find-compiler)
                              :seed chosen-seed
                              :count count
                              :jobs jobs)))
      (report-tally (check-all (lambda (test) (judge-test bench test))
                               tests
                               :jobs jobs
                               :name (lambda (test) (name-test test chosen-seed)))
                    "tests of Random hold"))))

(run-driver #'main
            :about "Tests the modules of Random. VES names the compiler. The judges need gcc, GMP
and MPFR."
            :words "[values, streams, exact, counts, statistics, source, keys, facts, refused] ..."
            :options '(("--target NAME" :texts nil "a target for the first three parts, else all")
                       ("--count N" :whole 20000 "how many cases for each exact function")
                       ("--seed N" :whole nil "the seed of a run to repeat, else a new one")
                       ("--jobs N" :whole nil "how many tests run at a time")))
