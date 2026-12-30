;;;; Builds a project and keeps all that the compiler says of it.

(defpackage :compiling
  (:use :cl :ves-base)
  (:export #:build-program #:find-program #:find-exit-code))

(in-package :compiling)

(defparameter *seconds-of-a-build* 60)

(defun find-program (folder)
  (join-path folder "build" "program"))

(defun find-exit-code (outcome)
  "A signal counts below zero."
  (or (outcome-code outcome) (- (outcome-signal outcome))))

(defun describe-build (outcome)
  (cond
    ((outcome-timed-out outcome)
     (format nil "the compiler takes over ~d seconds" *seconds-of-a-build*))
    ((string/= (outcome-errors outcome) "") (outcome-errors outcome))
    (t (format nil "the compiler ends with ~d" (find-exit-code outcome)))))

(defun build-program (compiler folder text)
  "NIL when the program is there, or else what the compiler has to say."
  (let ((program (find-program folder)))
    (when (is-file program)
      (delete-path program))

    (write-text (join-path folder "src" "main.ves") text)
    (make-folder (join-path folder "build"))

    (let ((outcome (run-program (list compiler folder "all") :seconds *seconds-of-a-build*)))
      (unless (and (has-succeeded outcome) (is-file program))
        (describe-build outcome)))))
