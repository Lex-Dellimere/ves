;;;; Named checks of a driver, those that its build alone answers, and how they are told.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :drivers (merge-pathnames "drivers.lisp" *load-truename*))

(defpackage :driver-checks
  (:use :cl :drivers)
  (:import-from :ves-base #:print-line #:contains)
  (:import-from :ves-base/patterns #:find-matches)
  (:export #:make-check #:check-one-track #:check-proofs #:list-misuse-checks #:report-check))

(in-package :driver-checks)

(defconstant +most-shown+ 3)

(defparameter *unproven* "(error\\[V\\d+\\]: [^\\n]+)\\nat stdlib/crypto/units/")

(defstruct (check (:constructor make-check (title wrong)))
  "wrong is a list of texts, empty when all is as wanted."
  title wrong)

(defun check-one-track (title tracks)
  "Runs with different secrets that must not differ. Each track begins with its steps."
  (let ((count (length (remove-duplicates tracks :test #'equal))))
    (make-check title
                (unless (and (= count 1) (plusp (first (first tracks))))
                  (list (format nil "~D paths" count))))))

(defun check-proofs (name)
  "The messages have to be those of a whole build, or nothing would be known."
  (let ((messages (list-driver-messages name "mailbox" "Errors")))
    (make-check "every line of the driver is proven"
                (if (or (contains "error[" messages) (contains " functions of " messages))
                    (mapcar #'second (find-matches *unproven* messages))
                    (list messages)))))

(defun check-misuse (name title code lines)
  "code is the error that the lines must give, or nil if they are right."
  (let ((found (mapcar #'second (find-matches "error\\[(V\\d+)\\]"
                                              (list-line-messages name title lines)))))
    (make-check (if code (format nil "refused: ~A" title) title)
                (unless (if code
                            (member code found :test #'string=)
                            (null found))
                  (list (format nil "wanted ~A, got ~A" code found))))))

(defun list-misuse-checks (name misuses)
  "misuses holds lists of a title, an error and lines."
  (loop for (title code lines) in misuses
        collect (check-misuse name title code lines)))

(defun report-check (name check)
  "Prints a check and gives whether all is as wanted."
  (let ((wrong (check-wrong check)))
    (print-line "~14A ~44A ~:[as wanted~;~:*~{~A~^; ~}~]" name (check-title check)
                (subseq wrong 0 (min +most-shown+ (length wrong))))

    (null wrong)))

(provide :driver-checks)
