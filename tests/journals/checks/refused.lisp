;;;; Programs about journals that the build has to refuse, each with its code and its words.

(in-package :journal-checks)

(defun find-words (name)
  "The words that messages.txt asks of this program, none if the code is enough."
  (let* ((start (format nil "~A " name))
         (line (find-if (lambda (line) (starts-with start line))
                        (split-lines (read-text (join-path *home* "refused/messages.txt"))))))
    (if line
        (subseq line (length start))
        "")))

(defun is-refusal (message code words)
  "Whether the message has the code, then the words, then the file."
  (let ((head (format nil "error[~A]" code)))
    (and (starts-with head message)
         (let ((place (search words message :start2 (length head))))
           (and place
                (search "src/main.ves" message :start2 (+ place (length words)))
                t)))))

(defun drop-warnings (lines)
  (member-if (lambda (line) (starts-with "error[" line)) lines))

(defun check-one-refused (work file)
  (let* ((name (base-name file ".ves"))
         (project (join-path work name)))
    (write-project project (read-text file))

    (let* ((made (run-deep (list "timeout" "20" (find-compiler) "check" project)))
           (lines (drop-warnings (split-lines (outcome-output made))))
           (message (format nil "~{~A ~}" (subseq lines 0 (min 2 (length lines)))))
           (code (first (split-text name "_"))))
      (report-check name
                    (is-refusal message code (find-words name))
                    (format nil ": ~A" message)))))

(defun check-refused (work)
  (let* ((files (list-files (join-path *home* "refused") :pattern "*.ves"))
         (results (loop for file in files
                        collect (check-one-refused work (join-path *home* "refused" file)))))
    (and results (every #'identity results))))
