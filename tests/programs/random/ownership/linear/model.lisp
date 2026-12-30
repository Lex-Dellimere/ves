;;;; The book of handles: what a run printed has to make, end and lend each handle the right way.

(defpackage :linear-model
  (:use :cl)
  (:export #:check-ledger))

(in-package :linear-model)

(defparameter *most-named* 5)

(defun find-digits-end (text start)
  (or (position-if-not #'digit-char-p text :start start)
      (length text)))

(defun find-marked-numbers (mark text)
  "The digits behind each place of the mark, with the place where they end."
  (loop for place = (position mark text) then (position mark text :start (1+ place))
        while place
        for start = (1+ place)
        for end = (find-digits-end text start)
        when (> end start)
          collect (cons (subseq text start end) end)))

(defun count-numbers (mark text)
  (let ((counts (make-hash-table :test #'equal)))
    (loop for (digits) in (find-marked-numbers mark text)
          do (incf (gethash digits counts 0)))

    counts))

(defun read-lent-count (text place)
  "The number behind a colon at the place, which follows a blank, or NIL."
  (let ((start (+ place 2)))
    (when (and (< start (length text))
               (string= " :" text :start2 place :end2 start)
               (digit-char-p (char text start)))
      (parse-integer text :start start :end (find-digits-end text start)))))

(defun read-lent-counts (text)
  "For each handle that ended, how often it was lent."
  (let ((lent (make-hash-table :test #'equal)))
    (loop for (digits . end) in (find-marked-numbers #\- text)
          for count = (read-lent-count text end)
          when count
            do (setf (gethash digits lent) count))

    lent))

(defun list-wrong-numbers (counts is-wrong)
  "The numbers of the table for which the test holds, the lowest first."
  (sort (loop for digits being the hash-keys of counts using (hash-value count)
              when (funcall is-wrong digits count)
                collect (parse-integer digits))
        #'<))

(defun describe-numbers (words numbers)
  (when numbers
    (format nil "~a [~{~d~^, ~}]" words (subseq numbers 0 (min *most-named* (length numbers))))))

(defun check-ledger (output)
  "Says what is wrong with the handles that a run printed, or an empty text."
  (let* ((made (count-numbers #\+ output))
         (ended (count-numbers #\- output))
         (begun (count-numbers #\^ output))
         (lost (list-wrong-numbers made (lambda (digits count)
                                          (declare (ignore count))
                                          (zerop (gethash digits ended 0)))))
         (twice (list-wrong-numbers ended (lambda (digits count)
                                            (> count (gethash digits made 0)))))
         (apart (list-wrong-numbers (read-lent-counts output)
                                    (lambda (digits count)
                                      (/= (gethash digits begun 0) count)))))
    (format nil "~{~a~^ ~}"
            (remove nil (list (describe-numbers "lost" lost)
                              (describe-numbers "ended too often" twice)
                              (describe-numbers "leases and releases differ" apart))))))
