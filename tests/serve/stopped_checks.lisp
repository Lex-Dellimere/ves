;;;; A small program in an editor, and checks of its text that a test stops while they run.

(defpackage :stopped-checks
  (:use :cl :ves-base :ves-base/json :checks :processes :text-places :editor :workspace)
  (:export #:with-halves #:*halves* #:*changed-halves* #:open-and-rest #:await-rest
           #:stop-check #:continue-check #:kill-check))

(in-package :stopped-checks)

(defparameter *halves* (read-source "halves.ves"))

(defparameter *changed-halves*
  (replace-once *halves* "second = first +% 1" "second = limit +% first")
  "Another line of the program, of which the service knows nothing before it is checked.")

(defmacro with-halves ((workspace &rest editor-options) &body body)
  "Binds the program in a project of its own. No file is open yet."
  `(with-workspace (,workspace (make-files "build.ves" (read-source "build.ves") *main* *halves*)
                    :editor ,editor-options)
     ,@body))

(defun list-checks (workspace)
  "The processes of the service that check a text."
  (list-children (editor-id (workspace-editor workspace))))

(defun await-rest (workspace)
  "Waits until no check runs. Each one begins at most half a second after the last answer."
  (sleep 0.5)
  (check-that "the service comes to rest"
              (await (lambda () (null (list-checks workspace))) :seconds 30)))

(defun open-and-rest (workspace)
  (open-file workspace)
  (check-main workspace)
  (await-rest workspace))

(defun stop-check (workspace &optional known)
  "Stops a check that is none of the known ones, and gives its process."
  (loop with end = (+ (get-internal-real-time) (* 20 internal-time-units-per-second))
        for check = (find-if #'stop-process (set-difference (list-checks workspace) known))
        when check
          return check
        when (> (get-internal-real-time) end)
          do (error "no check could be stopped")
        do (sleep 0.0005)))

(defun continue-check (check)
  (send-signal check sb-posix:sigcont))

(defun kill-check (check)
  (send-signal check sb-posix:sigkill))
