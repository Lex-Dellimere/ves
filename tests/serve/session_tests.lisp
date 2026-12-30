;;;; The recorded sessions of an editor.

(defpackage :session-tests
  (:use :cl :ves-base :ves-base/json :checks :recorded-steps))

(in-package :session-tests)

(defun check-session (name)
  (let ((differences '()))
    (run-session (read-session name)
                 (lambda (step answer)
                   (unless (is-same answer (find-json step "answer"))
                     (push (format nil "~A gives ~A, wanted ~A"
                                   (describe-step step)
                                   (describe-value answer)
                                   (describe-value (find-json step "answer")))
                           differences))))
    (check-same "steps that differ" (reverse differences) '())))

(defun test-recorded-sessions ()
  (check-each #'check-session (list-sessions) :name #'identity))
