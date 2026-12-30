;;;; Questions to a test program, in the form that shared/questions.ves reads.

(require :octets (merge-pathnames "models/octets.lisp" *load-truename*))

(defpackage :questions
  (:use :cl :octets)
  (:export #:question #:make-question #:make-probe #:question-name #:question-work
           #:question-fields #:question-wanted #:question-is-start
           #:pack-question #:list-batches #:read-answers #:is-right))

(in-package :questions)

(defconstant +field-count+ 6)

(defparameter *room* 4000000
  "The bytes that a program reads in one run.")

(defstruct (question (:constructor make-question (name work fields wanted &key is-start)))
  "The whole answer must equal wanted, or start with it when is-start is true."
  name work fields wanted is-start)

(defun make-probe (work &rest fields)
  "A question whose answer is not compared."
  (make-question "" work fields (make-octets 0)))

(defun pack-field (field)
  (join-octets (write-little (length field) 2) field))

(defun pack-question (question)
  (let ((fields (question-fields question)))
    (assert (<= (length fields) +field-count+))

    (join-octets (write-little (question-work question) 1)
                 (join-list (mapcar #'pack-field fields))
                 (make-octets (* 2 (- +field-count+ (length fields)))))))

(defun list-batches (questions)
  "Splits questions into lists that a program can read in one run."
  (let ((batches '())
        (batch '())
        (size 0))
    (dolist (question questions)
      (let ((packed-size (length (pack-question question))))
        (when (> (+ size packed-size) *room*)
          (push (nreverse batch) batches)
          (setf batch '())
          (setf size 0))

        (push question batch)
        (incf size packed-size)))

    (nreverse (if batch
                  (cons (nreverse batch) batches)
                  batches))))

(defun read-answers (printed)
  (loop with place = 0
        while (<= (+ place 2) (length printed))
        collect (let* ((first (+ place 2))
                       (size (read-little (subseq printed place first)))
                       (end (min (+ first size) (length printed))))
                  (setf place end)
                  (subseq printed first end))))

(defun is-right (question answer)
  "answer is nil when the program gave none."
  (let ((wanted (question-wanted question)))
    (and answer
         (if (question-is-start question)
             (>= (length answer) (length wanted))
             (= (length answer) (length wanted)))
         (equalp wanted (subseq answer 0 (length wanted))))))

(provide :questions)
