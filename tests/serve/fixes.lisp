;;;; Small programs with a mistake, and the fix that the service offers for it.

(defpackage :fixes
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace)
  (:export #:program #:program-below #:list-lines #:fill-in #:list-edits #:check-only-fix
           #:check-fixes))

(in-package :fixes)

(defun list-lines (&rest lines)
  (format nil "~{~A~%~}" lines))

(defun program-below (top &rest lines)
  "A program that runs these lines at its start, with other items above it."
  (join-texts (list top
                    (list-lines "reactor Main {" "    on start {")
                    (format nil "~{        ~A~%~}" lines)
                    (list-lines "    }" "}"))))

(defun program (&rest lines)
  (apply #'program-below "" lines))

(defun fill-in (template word)
  "The template with the word in the place of WORD."
  (replace-once template "WORD" word))

(defun list-edits (workspace action &optional (name *main*))
  "The edits of an action, which has to change this file alone."
  (let ((changes (read-field action "edit" "changes")))
    (check-same "the files that it changes"
                (loop for uri being the hash-keys of changes collect uri)
                (list (make-uri (locate workspace name))))

    (gethash (make-uri (locate workspace name)) changes)))

(defun check-fix (workspace action wanted name kinds)
  "The fix leads to the wanted text, and the program with it has no message of these kinds."
  (let ((mended (apply-edits (shown-text workspace name) (list-edits workspace action name))))
    (check-same (read-field action "title") mended wanted)
    (write-file workspace mended name)
    (check-same "messages of the build after the fix"
                (list-refusals workspace :kinds kinds)
                '())))

(defun check-fixes (workspace notices wanted &key (name *main*) (kinds '("error[" "warning[")))
  "The first message on the file has a fix for each of the wanted texts, in their order."
  (let* ((shown (or (list-shown workspace notices name)
                    (error "no message")))
         (actions (coerce (ask-fixes workspace (read-field (first shown) "range") name) 'list)))
    (check-same (format nil "fixes for ~A" (read-field (first shown) "message"))
                (length actions)
                (length wanted))

    (loop for action in actions
          for text in wanted
          do (check-fix workspace action text name kinds))))

(defun check-only-fix (workspace notices wanted &rest options)
  "The options are those of check-fixes."
  (apply #'check-fixes workspace notices (list wanted) options))
