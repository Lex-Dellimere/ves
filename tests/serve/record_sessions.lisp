;;;; Writes the answers of the recorded sessions again:
;;;; sbcl --script tests/serve/record_sessions.lisp [session ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "../live/checks" "../live/parts" "text_places" "editor" "workspace"
                       "recorded_steps")

(defpackage :record-sessions
  (:use :cl :ves-base :checks :parts :editor :recorded-steps))

(in-package :record-sessions)

(defun record (name)
  (let ((session (read-session name))
        (steps '()))
    (run-session session (lambda (step answer)
                           (push (add-fields step "answer" answer) steps)))
    (write-session name (read-field session "project") (reverse steps))
    (print-line "recorded ~A, ~D steps" name (length steps))))

(defun main (&key words)
  (dolist (name (or words (list-sessions)))
    (with-work-folder (folder)
      (let ((*work-folder* folder))
        (record name))))

  0)

(ves-base:run-driver #'main
                     :about "Writes the answers in tests/serve/sessions. VES names the compiler."
                     :words "the names of the sessions, or none for all")
