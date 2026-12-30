;;;; Builds each program of tests/programs with its values kept and compares what it prints:
;;;; sbcl --script tests/live/kept_programs.lisp [name ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "checks" "service" "debug_tables")

(defpackage :kept-programs
  (:use :cl :ves-base :ves-base/json :checks :debug-tables :service))

(in-package :kept-programs)

(defparameter *programs* (project-path "tests/programs"))
(defparameter *no-programs* '("shared" "random" "operators"))

(defun has-wide-lanes (name)
  "Whether the program needs a processor with AVX-512."
  (let ((path (join-path *programs* name "build.ves")))
    (and (is-file path)
         (contains "lanes = 512" (read-text path)))))

(defun list-programs ()
  "The names of all that this processor can run."
  (let ((names (set-difference (list-folders *programs*) *no-programs* :test #'string=))
        (is-wide (contains "avx512f" (read-text "/proc/cpuinfo"))))
    (sort (remove-if (lambda (name)
                       (and (not is-wide) (has-wide-lanes name)))
                     names)
          #'string<)))

(defun copy-program (name folder)
  "What a program does not bring itself comes from the folder shared."
  (copy-folder (join-path *programs* name) folder)

  (loop for (file target) in '(("show.ves" "src/show.ves") ("build.ves" "build.ves"))
        for path = (join-path folder target)
        unless (is-file path)
          do (copy-file (join-path *programs* "shared" file) path)))

(defun build-program (folder target)
  "NIL when the program is built and has its tables, or what is wrong."
  (with-service (service)
    (let ((result (ask service "build" "path" folder "board" target "keeps_values" t)))
      (cond ((not (read-field result "succeeded"))
             (format nil "does not build: ~A"
                     (describe-value (read-field result "diagnostics"))))
            ((null (read-tables (join-path folder "build/program")))
             "has no table")))))

(defun list-words (folder)
  (let ((path (join-path folder "arguments.txt")))
    (when (is-file path)
      (split-words (substitute #\Space #\Newline (read-text path))))))

(defun compare-errors (folder outcome)
  (let ((path (join-path folder "errors.txt")))
    (when (and (is-file path)
               (not (equalp (outcome-errors outcome) (read-bytes path))))
      (format nil "reports ~S" (cut-text (decode-text (outcome-errors outcome)) 100)))))

(defun compare-output (folder runner)
  "NIL when the program prints what it should, or what is wrong."
  (let* ((outcome (run-program (append runner
                                       (list (join-path folder "build/program"))
                                       (list-words folder))
                               :form :bytes
                               :seconds 20))
         (printed (concatenate '(vector (unsigned-byte 8))
                               (outcome-output outcome)
                               (encode-text (format nil "exit ~D~%" (outcome-code outcome))))))
    (if (equalp printed (read-bytes (join-path folder "expected.txt")))
        (compare-errors folder outcome)
        (format nil "prints something else, exit ~A, signal ~A"
                (outcome-code outcome) (outcome-signal outcome)))))

(defun check-program (name target runner)
  (with-work-folder (folder)
    (copy-program name folder)

    (or (build-program folder target)
        (compare-output folder runner))))

(defun main (&key words target runner)
  (report-tally (check-all (lambda (name)
                             (check-program name target (split-words runner)))
                           (or words (list-programs)))
                "programs pass"))

(run-driver #'main
            :about "Runs the test programs with their values kept. VES names the compiler."
            :words "the names of the programs, or none for all"
            :options '(("--target NAME" :text "LinuxX86_64" "the target of the builds")
                       ("--runner WORDS" :text "" "the command in front of each program")))
