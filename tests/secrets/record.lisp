;;;; Fires an NMI at each instruction of a secret function and reads the crash record that is left.

(defpackage :crash-record
  (:use :cl :ves-base :remote-core :traces :secret-boards :secret-projects)
  (:export #:test-record))

(in-package :crash-record)

(defparameter *record-place* #x2001FFC0)

(defparameter *record-size* 64)

(defparameter *compared-size* 60)

(defparameter *nmi-place* #xE000ED04)

(defparameter *nmi-value* (ash 1 31))

(defstruct places
  "Where the secret function starts, and the function that runs when the record is kept."
  start
  kept)

(defun find-places (program)
  (make-places :start (find-function program "mixed")
               :kept (find-function program "end_by_policy")))

(defun trace-call (core start)
  "The places of all instructions that one call of the function runs."
  (run-to core start)
  (trace-until core (read-link core *feather*)))

(defun clear-record (core)
  (write-memory core
                *record-place*
                (make-array *record-size* :element-type '(unsigned-byte 8) :initial-element 0)))

(defun read-record-after (core places trace index)
  "The record that is left when an NMI comes before the instruction with this index."
  (clear-record core)
  (reset-board core)
  (run-to core (places-start places))
  (go-to-step core trace index)
  (write-word core *nmi-place* *nmi-value*)
  (run-to core (places-kept places))

  (let ((record (read-memory core *record-place* *record-size*)))
    (when (every #'zerop record)
      (error "no record is kept for the instruction ~d" index))

    record))

(defun list-records (compiler folder key)
  "The record for each instruction of the function, with one key."
  (let* ((program (build-for-board compiler "record" *feather* folder key))
         (places (find-places program)))
    (with-board (core *feather* program)
      (let ((trace (trace-call core (places-start places))))
        (loop for index below (length trace)
              collect (read-record-after core places trace index))))))

(defun list-different-words (one two)
  (loop for start from 0 below *compared-size* by 4
        unless (equalp (subseq one start (+ start 4)) (subseq two start (+ start 4)))
          collect (floor start 4)))

(defun compare-records (one two)
  "NIL when both keys leave the same record, which is sent out after a reset."
  (let ((words (list-different-words one two)))
    (when words
      (format nil "leaves the key in the words~{ ~d~}" words))))

(defun test-record (compiler)
  "How many instructions got an NMI, and what each of them leaves."
  (destructuring-bind (first-records second-records)
      (run-with-keys (lambda (folder key) (list-records compiler folder key)))
    (values (length first-records)
            (loop for one in first-records
                  for two in second-records
                  for index from 0
                  for complaint = (compare-records one two)
                  when complaint
                    collect (format nil "an NMI before instruction ~d ~a" index complaint)))))
