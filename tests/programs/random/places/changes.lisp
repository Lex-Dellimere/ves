;;;; Records, choices and lists held in memory and changed through calls, against a model.

(defpackage :changes
  (:use :cl :changes-statements :changes-writer :changes-texts)
  (:import-from :ves-base/texts #:split-lines)
  (:import-from :routines #:make-program)
  (:export #:write-program #:write-run-programs))

(in-package :changes)

(defparameter *numbers* '(0 7 3000000019)
  "The arguments that the program is run with, one run for each.")

(defun list-wanted (draft number)
  "The lines of the World that was built at build time, if any, and of the one built at run time."
  (let* ((known (draft-known draft))
         (built (if known (run-draft draft known) "")))
    (split-lines (concatenate 'string built (run-draft draft number)))))

(defun make-run-program (draft text number)
  (make-program :text text
                :wanted (list-wanted draft number)
                :proof "Flow"
                :most-faults 2
                :arguments (list number)
                :answers-on-output t
                :shared-files '("build.ves" "show.ves")
                :exit-code 0))

(defun write-run-programs (draft)
  "One program for each number that it is run with, or a single one that is skipped."
  (let ((text (print-draft draft)))
    (handler-case (loop for number in *numbers*
                        collect (make-run-program draft text number))
      (too-long ()
        (list (make-program :text text :untried (list :skipped "")))))))

(defun write-program (seed)
  "The program with what it has to print for the first of its numbers."
  (first (write-run-programs (make-seed-draft seed))))
