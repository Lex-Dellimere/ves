;;;; Runs every random test for a while, one after the other, from a seed of its own each time.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "programs/random/shared/word_model" "programs/random/shared/routines"
                       "programs/random/kinds")

(defpackage :random-tests
  (:use :cl :ves-base :random-kinds)
  (:import-from :ves-base/options #:read-options))

(in-package :random-tests)

(defparameter *kinds-run-by-hand* '("deadline_model")
  "deadline_model holds the rule of the deadlines against a model of a core, without the compiler.")

(defparameter *tests-on-targets*
  '("values@LinuxThumb" "memory@LinuxRISCV64" "expressions@LinuxCortexM0"
    "memory@LinuxCortexM0" "crowded@LinuxCortexM0" "floats@LinuxCortexM0"
    "gathered_bytes@LinuxCortexM0")
  "A name with a target behind it runs there. The build works values out itself, and on 32 bits
it does so in another way.")

(defparameter *time-factors*
  '(("proofs" . 6) ("levels" . 3) ("lanes" . 3) ("floats" . 3) ("moved" . 2))
  "These find their faults in few of their programs, so they get more time.")

(defparameter *folder* (join-path (this-folder) "programs" "random"))

(defstruct settings
  first-seed
  minutes
  jobs
  seconds
  keep)

(defun split-test-name (test-name)
  "The kind and its target, which may be missing."
  (split-text test-name "@"))

(defun find-minutes (kind settings)
  (* (settings-minutes settings)
     (or (cdr (assoc kind *time-factors* :test #'string=)) 1)))

(defun list-words (kind settings keep)
  "The options that run.lisp takes."
  (list "--first" (format nil "~d" (settings-first-seed settings))
        "--count" "100000"
        "--minutes" (format nil "~,3f" (find-minutes kind settings))
        "--jobs" (format nil "~d" (settings-jobs settings))
        "--keep" keep))

(defun start-test (kind target words seconds)
  (run-program (append (list "sbcl" "--script" (join-path *folder* "run.lisp") kind)
                       words
                       (when target
                         (list "--target" target)))
               :seconds seconds
               :join-errors t))

(defun list-test-names ()
  (append (remove-if (lambda (name) (member name *kinds-run-by-hand* :test #'string=))
                     (mapcar #'kind-name (list-kinds)))
          *tests-on-targets*))

(defun read-last-line (outcome)
  (or (first (last (split-lines (outcome-output outcome)))) ""))

(defun print-outcome (test-name settings outcome has-passed)
  (print-line "~a from ~d, exit ~a: ~a"
              test-name
              (settings-first-seed settings)
              (or (outcome-code outcome) "by a signal")
              (cut-text (read-last-line outcome) 200))

  (unless has-passed
    (dolist (line (last (split-lines (outcome-output outcome)) 6))
      (print-line "    ~a" (cut-text line 240)))))

(defun run-test (test-name settings)
  "Whether the test passed. Programs that failed stay in the folder of the test."
  (destructuring-bind (kind &optional target) (split-test-name test-name)
    (let* ((keep (join-path (settings-keep settings) test-name))
           (words (list-words kind settings keep))
           (outcome (start-test kind target words (settings-seconds settings)))
           (has-passed (has-succeeded outcome)))
      (print-outcome test-name settings outcome has-passed)

      (when (and has-passed (is-folder keep))
        (delete-folder keep))

      has-passed)))

(defun draw-first-seed ()
  (random 32000000 (make-random-state t)))

(defparameter *options*
  '(("--first SEED" :whole nil "the first seed, else FIRST, else a new one each time")
    ("--minutes N" :number nil "how long each test starts programs, else MINUTES, else 0.4")
    ("--jobs N" :whole nil "how many programs run at a time, else JOBS, else 4")
    ("--seconds N" :whole nil "after this time a test ends, else LIMIT, else 240")))

(defparameter *variables*
  '(("FIRST" . "--first") ("MINUTES" . "--minutes") ("LIMIT" . "--seconds"))
  "The variables that stand in for an option.")

(defun read-variables ()
  "The values of the variables, read in the way of the options that they stand in for."
  (read-options *options*
                (loop for (variable . option) in *variables*
                      for text = (environment-text variable)
                      when text
                        append (list option text))))

(defun choose-settings (first minutes jobs seconds)
  (let* ((variables (read-variables))
         (first-seed (or first (getf variables :first) (draw-first-seed))))
    (make-settings :first-seed first-seed
                   :minutes (or minutes (getf variables :minutes) 0.4)
                   :jobs (or jobs (count-default-jobs))
                   :seconds (or seconds (getf variables :seconds) 240)
                   :keep (project-path "build" "test_runs"
                                       (format nil "random_~d" first-seed)))))

(defun main (&key words first minutes jobs seconds)
  (let* ((settings (choose-settings first minutes jobs seconds))
         (failed-count (loop for test-name in (or words (list-test-names))
                             count (not (run-test test-name settings)))))
    (print-line "~d random tests found something" failed-count)

    (if (zerop failed-count) 0 1)))

(run-driver #'main
            :about "Runs the random tests, each for a while. VES names the compiler."
            :words "[name or name@target] ..., else all tests"
            :options *options*)
