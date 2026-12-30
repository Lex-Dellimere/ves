;;;; Builds the compiler so that it gives out only two registers, and runs every program with it.

;; Nearly every value then lives in the frame. The words are a scratch folder and the number of
;; random programs.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :two-registers
  (:use :cl :ves-base :ves-tests))

(in-package :two-registers)

(defparameter *register-lists* "ves/x86/selection/selection.ves")

(defun copy-compiler (folder)
  (dolist (name '("ves" "tools" "core" "stdlib" "targets"))
    (let ((target (join-path folder name)))
      (when (is-folder target)
        (delete-folder target))

      (copy-folder (project-path name) target)))

  (copy-file (project-path "build.ves") (join-path folder "build.ves"))
  (make-folder (join-path folder "build")))

(defun cut-registers (folder)
  "Whether both lists of registers were found and cut."
  (let ((path (join-path folder *register-lists*)))
    (replace-in-file path "kept: u32 = 0xF028" "kept: u32 = 0x0008")
    (replace-in-file path "changed: u32 = 0x0FC0" "changed: u32 = 0x0080")

    (= 2 (count-if (lambda (line)
                     (or (contains "u32 = 0x0008" line) (contains "u32 = 0x0080" line)))
                   (split-lines (read-text path))))))

(defun build-round (compiler folder round)
  "The compiler that this round makes, or NIL."
  (let ((program (join-path folder "build/program"))
        (made (join-path folder (format nil "build/ves~D" round))))
    (when (is-file program)
      (delete-path program))

    (when (has-succeeded (build-project compiler folder :seconds 60 :stack :unlimited))
      (copy-file program made)
      (delete-path program)

      made)))

(defun build-rounds (folder)
  "Builds three times, each with the compiler of the round before. Says whether all went well."
  (loop with compiler = (project-path "seed/ves")
        for round from 1 to 3
        do (setf compiler (build-round compiler folder round))
        always compiler))

(defun run-suite (words compiler)
  (run-program words
               :environment (list (cons "VES" compiler))
               :stack :unlimited
               :take-line #'print-line))

(defun list-random-words (count)
  "The words that run so many random programs of expressions."
  (list "sbcl" "--script" (project-path "tests/programs/random/run.lisp") "expressions"
        "--count" count))

(defun run-suites (folder count)
  (let ((compiler (join-path folder "build/ves3")))
    (and (has-succeeded
          (run-suite (list "sbcl" "--script" (project-path "tests/run_programs.lisp")) compiler))
         (has-succeeded (run-suite (list-random-words count) compiler)))))

(defun stop-with (line)
  (print-line line)

  1)

(defun main (&key words)
  (unless words
    (return-from main (stop-with "give a scratch folder")))

  (destructuring-bind (folder &optional (count "300")) words
    (copy-compiler folder)

    (cond ((not (cut-registers folder))
           (stop-with (format nil "the register lists in ~A have changed, so this script needs ~
                                   new ones"
                              *register-lists*)))
          ((not (build-rounds folder))
           (stop-with "FAIL the compiler with two registers does not build itself"))
          ((not (has-same-bytes (join-path folder "build/ves2") (join-path folder "build/ves3")))
           (stop-with "FAIL the second and the third build differ"))
          ((run-suites folder count)
           0)
          (t 1))))

(run-driver #'main
            :about "Runs every program with a compiler that gives out two registers."
            :words "<scratch folder> [number of random programs]")
