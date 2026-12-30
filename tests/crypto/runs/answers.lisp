;;;; Asks a test program its questions and compares the answers.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :questions (merge-pathnames "../questions.lisp" *load-truename*))
(require :targets (merge-pathnames "targets.lisp" *load-truename*))

(defpackage :answers
  (:use :cl :questions :targets)
  (:import-from :octets #:join-list #:print-hex)
  (:import-from :ves-base #:run-program #:outcome-output #:outcome-errors #:outcome-code
                #:outcome-signal #:has-succeeded #:print-line #:decode-text)
  (:export #:ask-questions #:list-wrong-answers #:report-answers))

(in-package :answers)

(defconstant +most-seconds+ 900)
(defconstant +most-shown+ 5)

(defun print-start (octets)
  (print-hex (subseq octets 0 (min 32 (length octets)))))

(defun describe-answer (question answer)
  "answer is nil when the program gave none."
  (format nil "~A: wanted ~A, got ~A"
          (question-name question)
          (print-start (question-wanted question))
          (if answer (print-start answer) "no answer")))

(defun describe-end (outcome)
  (let ((errors (decode-text (outcome-errors outcome))))
    (format nil "exit ~A: ~A"
            (or (outcome-code outcome) (format nil "by signal ~A" (outcome-signal outcome)))
            (subseq errors (max 0 (- (length errors) 300))))))

(defun ask-questions (program target questions &key (seconds +most-seconds+))
  "The answers to as many questions as a program reads in one run, and how the run ended."
  (let ((outcome (run-program (append (find-runner target) (list program))
                              :input (join-list (mapcar #'pack-question questions))
                              :seconds seconds
                              :form :bytes)))
    (values (read-answers (outcome-output outcome)) outcome)))

(defun check-batch (program target batch)
  (multiple-value-bind (answers outcome) (ask-questions program target batch)
    (append (loop for question in batch
                  for answer = (pop answers)
                  unless (is-right question answer)
                    collect (describe-answer question answer))
            (unless (has-succeeded outcome)
              (list (describe-end outcome))))))

(defun list-wrong-answers (program target questions)
  "A line for each wrong answer, and one for each run that ended badly."
  (loop for batch in (list-batches questions)
        append (check-batch program target batch)))

(defun report-answers (title target count wrong)
  "Prints how many of the questions were answered rightly and gives whether all were."
  (print-line "~12A ~13A ~D of ~D vectors pass~{~%    ~A~}"
              title
              target
              (max 0 (- count (length wrong)))
              count
              (subseq wrong 0 (min +most-shown+ (length wrong))))

  (and (plusp count) (null wrong)))

(provide :answers)
