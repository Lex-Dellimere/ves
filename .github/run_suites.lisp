;;;; Runs the test suites of each group and ends with 1 when one of them fails.

;; VES=<compiler> JOBS=<programs at a time> run_suites.lisp GROUP...
;; Each suite leaves what it printed in build/suites.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")

(defpackage :run-suites
  (:use :cl :ves-base :ves-base/patterns))

(in-package :run-suites)

(ves-loader:load-parts "suites/groups" "suites/judge")

(defun count-processors ()
  (string-trim '(#\Newline) (outcome-output (run-program '("nproc")))))

(defun make-run-settings ()
  (let ((logs (project-path "build" "suites")))
    (make-folder logs)

    (make-settings
     :logs logs
     :summary (environment-text "GITHUB_STEP_SUMMARY" "/dev/null")
     :environment (list (cons "VES" (name-compiler))
                        (cons "JOBS" (environment-text "JOBS" (count-processors)))))))

(defun run-group (suites settings)
  "Whether every suite of the group passes."
  (let ((results (loop for suite in suites
                       collect (run-suite suite settings))))
    (every #'identity results)))

(defun main (&key words)
  (let ((settings (make-run-settings))
        (failed nil))
    (append-text (settings-summary settings)
                 (format nil "| Suite | Result | Time |~%|---|---|---|~%"))

    (dolist (name words)
      (let ((suites (list-suites name)))
        (unless suites
          (print-line "there is no group ~A" name)

          (return-from main 2))

        (unless (run-group suites settings)
          (setf failed t))))

    (if failed 1 0)))

(run-driver #'main :about "Runs groups of test suites." :words "group...")
