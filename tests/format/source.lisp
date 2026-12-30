;;;; Copies of the sources, and what the compiler makes of a folder.

(in-package :run-format)

(defparameter *tops* '("ves" "tools" "core" "stdlib" "targets"))

(defstruct build
  "What the compiler made of a folder."
  code
  codes
  program
  said)

(defun make-text-table (texts)
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name . text) in texts
          do (setf (gethash name table) text))

    table))

(defun copy-source (source folder)
  (dolist (top *tops*)
    (when (is-folder (join-path source top))
      (copy-folder (join-path source top) (join-path folder top))))

  (copy-file (join-path source "build.ves") (join-path folder "build.ves")))

(defun empty-folder (folder)
  "A folder with an empty build/ and nothing else."
  (when (is-folder folder)
    (delete-folder folder))

  (make-folder (join-path folder "build")))

(defun compile-folder (compiler folder)
  (let ((program (join-path folder "build/program")))
    (when (is-file program)
      (delete-path program))

    (let ((outcome (run-program (list compiler folder "all") :stack :unlimited)))
      (make-build :code (find-shell-code outcome)
                  :codes (sort (mapcar #'second
                                       (find-matches "(?m)^(?:error|warning)\\[(V\\d+)\\]"
                                                     (outcome-errors outcome)))
                               #'string<)
                  :program (and (is-file program) (read-bytes program))
                  :said (outcome-errors outcome)))))

(defun has-same-messages (one other)
  (and (eql (build-code one) (build-code other))
       (equal (build-codes one) (build-codes other))))

(defun has-same-program (one other)
  (and (build-program one)
       (build-program other)
       (equalp (build-program one) (build-program other))))

(defun write-project (folder files)
  (empty-folder folder)

  (unless (assoc "build.ves" files :test #'string=)
    (write-text (join-path folder "build.ves") ""))

  (loop for (path . text) in files
        do (write-text (join-path folder path) text)))
