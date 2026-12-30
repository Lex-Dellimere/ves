;;;; The package that a driver uses. It offers what the parts of the base export.

(defpackage :ves-base/all
  (:use :cl))

(in-package :ves-base/all)

(defparameter *offered-parts*
  '(:ves-base/texts :ves-base/files :ves-base/folders :ves-base/places :ves-base/programs
    :ves-base/faults :ves-base/jobs :ves-base/counting :ves-base/options
    :ves-base/compiler :ves-base/driver :ves-base/seeded-random))

(defparameter *names-kept-inside*
  '("CALL-ON-PATH" "LIST-NAMES" "MAKE-WORK-FOLDER" "NOTE-FAULT" "CALL-WITH-FAULTS" "FAIL-WORDS"
    "COMMAND-LINE-FAULT" "READ-OPTIONS" "DESCRIBE-OPTIONS" "CHANCE" "FAULT" "MESSAGE" "OUTCOME")
  "What only the base uses, and the names of its structures.")

(defun offer-names (part package)
  (do-external-symbols (name part)
    (unless (member (symbol-name name) *names-kept-inside* :test #'string=)
      (import name package)
      (export name package)))

  ;; A driver that defines a function under a name of the base gets a fault at once.
  (sb-ext:lock-package part))

(defpackage :ves-base
  (:use))

(dolist (part *offered-parts*)
  (offer-names part :ves-base))
