;;;; Runs the journals of Ves on flash that loses its power.

;; run.lisp [names] [--chip F405] [--part 0/4] [--quick] [--every 7] [--seed 1] [--first]
;; VES_FOLDER is the folder that holds build/ves, library and targets. TARGET is LinuxX86_64 or
;; LinuxThumb. --quick leaves out the second cut, and --every takes one step out of so many.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")

(require "sb-md5")

(defpackage :journal-power
  (:use :cl :ves-base :ves-base/patterns))

(in-package :journal-power)

(defparameter *home* (this-folder))

(ves-loader:load-parts "octets" "streams" "cells" "layout" "torn" "walk" "sources" "image"
                       "shared_memory" "flash_program" "build" "judge" "exploration" "cuts"
                       "histories" "storms" "bench" "cut_tests" "old_flash_tests" "version_tests"
                       "long_tests" "wear_tests")

(defparameter *tests*
  (list (cons "one" #'test-one)
        (cons "several" #'test-several)
        (cons "two_regions" #'test-two-regions)
        (cons "full" #'test-full)
        (cons "largest" #'test-largest)
        (cons "versions" #'test-versions)
        (cons "later_generations" #'test-later-generations)
        (cons "remains" #'test-remains)
        (cons "rollback" #'test-rollback)
        (cons "strangers" #'test-strangers)
        (cons "guests" #'test-guests)
        (cons "storm" #'test-storm)
        (cons "worn_storm" #'test-worn-storm)
        (cons "exchange" #'test-exchange)
        (cons "turning_bits" #'test-turning-bits)
        (cons "weak_supply" #'test-weak-supply)
        (cons "failures" #'test-failures)
        (cons "driver" #'test-driver)
        (cons "wear" #'test-wear)))

(defparameter *options*
  '(("--chip NAME"
     ("F405" "bytes" "halves" "G4" "H7" "Pico2" "pages" "many" "G4 many" "Pico2 many")
     nil "one chip alone")
    ("--part PART" :text "0/1" "one part of the cuts, such as 0/4")
    ("--every N" :whole 1 "one step out of so many")
    ("--seed N" :whole 1 "another seed gives other cuts")
    ("--quick" :flag nil "no second cut")
    ("--first" :flag nil "end after the first test that finds a fault")
    ("--steady" :flag nil "in worn_storm, two starts may not give different values")))

(defun find-ves-folder ()
  (real-path (environment-text "VES_FOLDER" (join-path *home* "../../.."))))

(defun run-test (bench name test)
  "The count of what the test found wrong."
  (handler-case (funcall test bench)
    (wrong (fault)
      (print-now "WRONG ~A, before any cut: ~A" name fault)

      1)))

(defun run-tests (bench names)
  "The count of the wrong results, and the count of the tests that ran."
  (let ((wrong 0)
        (ran 0))
    (loop for (name . test) in *tests*
          when (or (null names) (member name names :test #'string=))
            do (incf ran)
               (incf wrong (run-test bench name test))
               (close-bench bench)

               (when (and (plusp wrong) (options-first (bench-options bench)))
                 (loop-finish)))

    (values wrong ran)))

(defun run-in-folder (work options names)
  (let ((bench (make-bench :folder (find-ves-folder) :work work :options options)))
    (multiple-value-bind (wrong ran)
        (unwind-protect (run-tests bench names)
          (close-bench bench))
      (when (zerop ran)
        (print-line "no test has such a name"))

      (print-line "wrong in all: ~D" wrong)

      (if (and (plusp ran) (zerop wrong)) 0 1))))

(defun main (&key words chip part every seed quick first steady)
  (destructuring-bind (part-text parts-text) (split-text part "/")
    (let ((options (make-options :chip chip
                                 :part (parse-integer part-text)
                                 :parts (parse-integer parts-text)
                                 :every every
                                 :seed seed
                                 :quick quick
                                 :first first
                                 :steady steady))
          (base (join-path (find-ves-folder) "build/test_runs")))
      (make-folder base)

      (with-work-folder (work :parent base)
        (handler-case (run-in-folder work options words)
          ((or run-stopped build-failed) (fault)
            (format *error-output* "~A~%" fault)

            1))))))

(run-driver #'main
            :about "Runs the journals of Ves on flash that loses its power."
            :words "[names of tests]"
            :options *options*)
