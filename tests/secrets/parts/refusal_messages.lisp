;;;; Finds the message that stops a program, and tells whether a secret is the reason.

(defpackage :refusal-messages
  (:use :cl :ves-base)
  (:export #:*time-code* #:find-first-line #:find-own-error #:names-the-secret))

(in-package :refusal-messages)

(defparameter *time-code* "V1102")

(defparameter *way-codes* (list *time-code* "V1106"))

(defparameter *type-code* "V0510")

(defun find-first-line (text)
  (or (first (split-lines text)) ""))

(defun find-own-error (messages)
  "The first error that stands in the program itself and not in the library."
  (find-if (lambda (message)
             (and (string= (message-kind message) "error")
                  (message-place message)
                  (starts-with "src/main.ves" (message-place message))))
           (read-messages messages)))

(defun names-the-secret (message)
  "A type error counts when it names the secret in the type."
  (or (member (message-code message) *way-codes* :test #'string=)
      (and (string= (message-code message) *type-code*)
           (contains "secret" (message-words message)))))
