;;;; Runs a program as the journal checks do, and makes the files of a project.

(in-package :journal-checks)

(defun run-deep (words &key environment)
  "Runs with no limit on the stack and gives both outputs as one."
  (run-program words :environment environment :stack :unlimited :join-errors t))

(defun copy-settings (project)
  (copy-file (join-path *home* "build.ves") (join-path project "build.ves")))

(defun write-project (project source)
  (make-folder (join-path project "src"))
  (copy-settings project)
  (write-text (join-path project "src/main.ves") source))

(defun write-lines (lines)
  (format nil "~{~A~%~}" lines))

(defun report-check (name is-right &optional (detail ""))
  "Prints ok or FAIL with the name, and returns whether it is right."
  (if is-right
      (print-line "ok ~A" name)
      (print-line "FAIL ~A~A" name detail))

  is-right)

(defun name-compiler-folder ()
  "The folder that holds build/ves."
  (folder-of (folder-of (find-compiler))))
