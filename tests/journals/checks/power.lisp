;;;; The short run of the journals on a model of flash that loses its power.

(in-package :journal-checks)

(defun is-to-show (line)
  "Whether a line of the run says something else than that all is right."
  (not (or (contains "wrong 0" line)
           (starts-with "wear" line))))

(defun check-power ()
  (let ((made (run-program (list "timeout" "300" "sbcl" "--script"
                                 (join-path *home* "power/run.lisp")
                                 "--quick" "--every" "199")
                           :environment (list (cons "VES_FOLDER" (name-compiler-folder)))
                           :stack :unlimited)))
    (write-string (outcome-errors made) *error-output*)

    (dolist (line (split-lines (outcome-output made)))
      (when (is-to-show line)
        (print-line "~A" line)))

    (has-succeeded made)))
