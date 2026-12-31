;;;; Builds and runs programs with long chains of calls, sums and records: run.lisp [pattern].

;; want.txt holds what a program prints and its exit code, or "refused CODE PLACE".

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))
(ves-loader:load-parts "repeats")

(defpackage :run-deep
  (:use :cl :ves-base :ves-tests :repeats))

(in-package :run-deep)

(defparameter *sources* (this-folder))

(defun list-programs (filter)
  (choose-names (remove "shared" (list-folders *sources*) :test #'string=) filter))

(defun prepare-program (name folder)
  (let ((source (join-path *sources* name))
        (shared (join-path *sources* "shared")))
    (write-text (join-path folder "src/main.ves")
                (write-repeats (read-text (join-path source "main.txt"))))
    (copy-file (join-path source "build.ves") (join-path folder "build.ves"))

    (dolist (file (list-files shared :pattern "*.ves"))
      (copy-file (join-path shared file) (join-path folder "src" file)))))

(defun flatten-lines (text)
  "All lines as one, without spaces at its end."
  (string-right-trim " " (join-texts (split-lines text) " ")))

(defun find-first-fault (printed)
  (or (find-if (lambda (line) (or (starts-with "error" line) (starts-with "fault" line)))
               (split-lines printed))
      ""))

(defun judge-refusal (wanted said)
  (destructuring-bind (code place) wanted
    (unless (find-if (lambda (message)
                       (and (string= (message-kind message) "error")
                            (string= (message-code message) code)
                            (equal (message-place message) place)))
                     (read-messages said))
      (format nil "wants refused ~A ~A: ~A" code place (find-first-fault said)))))

(defun find-runner (build)
  (cond ((contains "LinuxArm64" build) (find-emulator "LinuxArm64"))
        ((contains "LinuxThumb" build) (find-emulator "LinuxThumb"))))

(defun run-built (name folder)
  "All that the program printed with its exit code, as one line."
  (let* ((source (join-path *sources* name))
         (words (append (find-runner (read-text (join-path source "build.ves")))
                        (list (join-path folder "build/program"))
                        (read-first-words (join-path source "arguments.txt"))))
         (outcome (run-program words :join-errors t :seconds 60)))
    (flatten-lines (format nil "~Aexit ~D~%" (outcome-output outcome) (find-shell-code outcome)))))

(defun judge-run (name folder said)
  (let ((wanted (flatten-lines (read-text (join-path *sources* name "want.txt"))))
        (got (if (is-executable (join-path folder "build/program"))
                 (run-built name folder)
                 "no program")))
    (unless (string= got wanted)
      (format nil "wants ~A, got ~A: ~A" wanted got (find-first-fault said)))))

(defun check-program (name compiler work)
  (let ((folder (join-path work name)))
    (prepare-program name folder)

    (let ((said (outcome-output (run-program (list compiler folder) :join-errors t :seconds 60)))
          (wanted (split-words (first (split-lines
                                       (read-text (join-path *sources* name "want.txt")))))))
      (if (equal (first wanted) "refused")
          (judge-refusal (rest wanted) said)
          (judge-run name folder said)))))

(defun main (&key words)
  (with-work-folder (work)
    (let ((compiler (find-compiler)))
      (report-tally (check-all (lambda (name) (check-program name compiler work))
                               (list-programs (first words)))
                    "deep programs are right"))))

(run-driver #'main :about "Builds and runs programs with long chains." :words "[pattern of a name]")
