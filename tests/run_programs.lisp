;;;; Builds and runs every program of tests/programs and those that tests/operators writes:
;;;; run_programs.lisp [pattern of a name].

;; VES is the compiler, TARGET the target in build.ves and RUN the command in front of a program.
;; CODE=Small builds the programs with that setting.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-programs
  (:use :cl :ves-base :ves-tests))

(in-package :run-programs)

(ves-loader:load-parts "lisp/bare_programs" "operators/package" "operators/integers"
                       "operators/forms" "operators/program" "operators/pairs"
                       "operators/divisions" "operators/constants" "operators/programs")

(defparameter *sources* (project-path "tests/programs"))
(defparameter *shared* (join-path *sources* "shared"))
(defvar *written* nil
  "The folder of the programs that tests/operators writes.")

(defstruct setting
  compiler
  target
  runner
  lines-shown
  work)

(defun find-source (name)
  (let ((stored (join-path *sources* name)))
    (if (is-folder stored)
        stored
        (join-path *written* name))))

(defun runs-on (name target)
  "A program with an only.txt runs on the targets that it names."
  (let ((only (join-path (find-source name) "only.txt")))
    (cond ((bare-programs:is-bare target)
           (bare-programs:runs-bare (find-source name)))
          ((is-file only)
           (member target (split-lines (read-text only)) :test #'string=))
          (t))))

(defun needs-wide-lanes (name)
  (let ((build (join-path *sources* name "build.ves")))
    (and (is-file build)
         (contains "lanes = 512" (read-text build)))))

(defun leave-out-wide (names)
  (if (contains "avx512f" (read-text "/proc/cpuinfo"))
      names
      (let ((wide (remove-if-not #'needs-wide-lanes (list-folders *sources*))))
        (print-line "left out, since this processor has no AVX-512: ~{~A~^ ~}" wide)

        (remove-if (lambda (name) (member name wide :test #'string=)) names))))

(defun list-programs (filter target)
  (let* ((folders (append (remove "shared" (list-folders *sources*) :test #'string=)
                          (list-folders *written*)))
         (names (remove-if-not (lambda (name) (runs-on name target))
                               (choose-names folders filter))))
    (leave-out-wide names)))

(defun prepare-program (name folder target)
  (let ((build (join-path folder "build.ves")))
    (copy-file (join-path *shared* "show.ves") (join-path folder "src/show.ves"))
    (copy-file (join-path *shared* "build.ves") build)
    (replace-in-file build "LinuxX86_64" target)

    (copy-folder (find-source name) folder)
    (replace-in-file build "LinuxX86_64" target)

    (when (bare-programs:is-bare target)
      (bare-programs:move-program folder *shared* target))

    (write-text build (code-size:add-code-size (read-text build)))
    (make-folder (join-path folder "build"))))

(defun list-arguments (source setting)
  "A bare program carries its arguments, since nobody hands it any."
  (unless (bare-programs:is-bare (setting-target setting))
    (read-first-words (join-path source "arguments.txt"))))

(defun find-seconds (target)
  (if (bare-programs:is-bare target)
      400
      (find-processor-seconds target)))

(defun run-once (name folder setting)
  "Writes printed.txt and errors.txt, and says whether the first is as expected."
  (let* ((source (find-source name))
         (words (append (setting-runner setting)
                        (list (join-path folder "build/program"))
                        (list-arguments source setting)))
         (outcome (run-program words
                               :form :bytes
                               :seconds 600
                               :processor-seconds (find-seconds (setting-target setting))))
         (printed (join-path folder "printed.txt")))
    (write-bytes printed (add-exit-line (outcome-output outcome)
                                        (bare-programs:correct-code (find-shell-code outcome)
                                                                    (setting-target setting))))
    (write-bytes (join-path folder "errors.txt") (outcome-errors outcome))

    (has-same-bytes (join-path source "expected.txt") printed)))

(defun count-tries (name)
  "A busy machine changes what a program with a timed.txt prints, so it gets more tries."
  (if (is-file (join-path *sources* name "timed.txt")) 5 1))

(defun find-right-try (name folder setting)
  "The number of the first try that printed what is expected, or NIL."
  (loop for try from 1 to (count-tries name)
        when (run-once name folder setting)
          return try))

(defun read-first-line (path)
  (let ((text (ves-base:decode-text (read-bytes path))))
    (or (first (split-lines text)) "")))

(defun judge-runs (name folder setting)
  (let* ((source (find-source name))
         (right-try (find-right-try name folder setting))
         (errors (join-path folder "errors.txt"))
         (wanted-errors (join-path source "errors.txt")))
    (cond ((not right-try)
           (describe-diff (join-path source "expected.txt")
                          (join-path folder "printed.txt")
                          :lines (setting-lines-shown setting)))
          ((and (is-file wanted-errors) (not (has-same-bytes wanted-errors errors)))
           (format nil "reports ~A, wanted ~A"
                   (read-first-line errors) (read-first-line wanted-errors)))
          ((> right-try 1)
           (print-line "note: ~A was right on try ~D of ~D" name right-try (count-tries name))))))

(defun check-program (name setting)
  (let ((folder (join-path (setting-work setting) name)))
    (prepare-program name folder (setting-target setting))

    (let ((built (build-project (setting-compiler setting) folder
                                :seconds 300
                                :processor-seconds 20)))
      (cond ((not (is-executable (join-path folder "build/program")))
             (format nil "does not compile: ~A" (join-first-lines (outcome-errors built) 3)))
            ((not (has-succeeded built))
             (format nil "builds, and the compiler ends with ~A" (find-shell-code built)))
            (t
             (judge-runs name folder setting))))))

(defun find-runner (target)
  "The words in front of a program: those of RUN, else the emulator of the target."
  (let ((given (split-words (environment-text "RUN" ""))))
    (cond (given)
          ((bare-programs:is-bare target) (bare-programs:find-bare-runner target))
          (t (find-emulator target)))))

(defun main (&key words)
  (with-work-folder (work)
    (setf *written* (join-path work "operators"))
    (operators:write-operator-programs *written*)

    (let* ((target (environment-text "TARGET" "LinuxX86_64"))
           (setting (make-setting
                     :compiler (find-compiler)
                     :target target
                     :runner (find-runner target)
                     :lines-shown (parse-integer (environment-text "LINES_SHOWN" "3"))
                     :work work))
           (names (list-programs (first words) target)))
      (report-tally (check-all (lambda (name) (check-program name setting)) names)
                    "programs pass"))))

(run-driver #'main
            :about "Builds and runs every program of tests/programs."
            :words "[pattern of a name]")
