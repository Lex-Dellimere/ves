;;;; What each group of tests hands to the checks: questions, secrets, leftovers and speeds.

(require :questions (merge-pathnames "questions.lisp" *load-truename*))

(defpackage :groups
  (:use :cl :octets :questions)
  (:export #:secret #:make-secret #:secret-name #:secret-maker #:secret-fillings
           #:leftover #:make-leftover #:leftover-name #:leftover-question #:leftover-hidden
           #:leftover-functions
           #:measure #:make-measure #:measure-per-octet #:measure-name #:measure-questions
           #:measure-units #:measure-unit
           #:group #:make-group #:add-group #:find-group #:group-name #:group-list-questions
           #:group-list-secrets #:group-list-leftovers #:group-list-speeds
           #:make-filling #:make-marked))

(in-package :groups)

(defconstant +all-fillings+ 6)

(defparameter *folder* (merge-pathnames "groups/" *load-truename*))

(defvar *groups* (make-hash-table :test #'equal))

(defstruct (secret (:constructor make-secret (name maker &key (fillings +all-fillings+))))
  "maker gives the question for a filling, a number below fillings."
  name maker fillings)

(defstruct (leftover (:constructor make-leftover (name question hidden &rest functions)))
  "hidden pairs names with secret bytes. A search stops at the end of each of the functions."
  name question hidden functions)

(defstruct (measure (:constructor make-measure (name questions units unit)))
  "Two questions that differ in so many units of work, such as bytes or calls."
  name questions units unit)

(defun measure-per-octet (name maker &optional (small 64) (large 1088))
  "maker gives the question for a size."
  (make-measure name
                (list (funcall maker small) (funcall maker large))
                (- large small)
                "a byte"))

(defun list-nothing (&rest ignored)
  (declare (ignore ignored))

  '())

(defstruct (group (:constructor make-group (name &key
                                                   list-questions
                                                   (list-secrets #'list-nothing)
                                                   (list-leftovers #'list-nothing)
                                                   (list-speeds #'list-nothing))))
  "list-leftovers takes a function such as make-marked, which gives bytes for a size and a number."
  name list-questions list-secrets list-leftovers list-speeds)

(defun add-group (group)
  (setf (gethash (group-name group) *groups*) group))

(defun find-group (name)
  "Loads the file of a group when it is asked for the first time."
  (unless (gethash name *groups*)
    (load (merge-pathnames (format nil "~A.lisp" name) *folder*)))

  (gethash name *groups*))

(defun make-pattern (size maker)
  "maker gives a number for each index, and its low byte counts."
  (let ((octets (make-octets size)))
    (dotimes (index size octets)
      (setf (aref octets index) (ldb (byte 8 0) (funcall maker index))))))

(defun make-filling (size filling)
  "Bytes of zeros, of ones, with one low bit, with one high bit, then mixed ones."
  (case filling
    (0 (make-octets size))
    (1 (make-octets size #xFF))
    (2 (join-octets #(#x01) (make-octets (1- size))))
    (3 (join-octets (make-octets (1- size)) #(#x80)))
    (t (make-pattern size (lambda (index) (+ (* index 73) (* filling 151)))))))

(defun make-marked (size number)
  "Bytes that are easy to tell from any others in memory, a different run for each number."
  (make-pattern size (lambda (index) (logxor (+ (* index 7) (* number 41)) #xA5))))

(provide :groups)
