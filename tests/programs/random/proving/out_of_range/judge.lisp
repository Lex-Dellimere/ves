;;;; What the refusals of a build and the runs of the calls say about a draft.

(defpackage :out-of-range-judge
  (:use :cl :out-of-range-model :out-of-range-draft)
  (:import-from :ves-base #:outcome-output #:outcome-errors #:outcome-code #:outcome-timed-out
                #:join-texts #:starts-with #:cut-text)
  (:export #:judge #:make-judge #:judge-draft #:take-out-refused #:list-call-words #:judge-call
           #:find-complaint #:summarize-findings))

(in-package :out-of-range-judge)

;; The refusals of a check for which its line can be taken out.
(defparameter *codes-of-checks*
  '("V0502" "V0503" "V0504" "V0508" "V0410" "V0412" "V0413" "V0415" "V0417"))

(defparameter *most-told* 4)

(defstruct judge
  "What has been found of one draft. A line that is taken out is a pair of the place of its
function and its place in that. The counts are of the calls that give what the model says."
  draft
  (taken-out (make-hash-table :test #'equal))
  (value-count 0)
  (fault-count 0)
  (complaints '()))

(defun take-out-line (judge function-place line code)
  "Takes out the refused line, and says whether it was in the program until now."
  (let* ((draft (judge-draft judge))
         (function (nth function-place (draft-functions draft)))
         (line-place (- line (nth function-place (draft-first-lines draft))))
         (refused (nth line-place (random-function-lines function)))
         (place (cons function-place line-place)))
    (when (and refused (line-is-passed refused))
      (push (format nil "claims that line ~d never passes, ~a" line code)
            (judge-complaints judge)))

    (unless (gethash place (judge-taken-out judge))
      (setf (gethash place (judge-taken-out judge)) t)

      (when refused
        (setf (line-is-taken-out refused) t))

      t)))

(defun take-out-refused (judge refusals)
  "Takes out each line of a refused check, and says whether one of them was still in. A check that
the model passes in some call may not be refused at the level Flow."
  (let ((first-lines (draft-first-lines (judge-draft judge)))
        (is-new nil))
    (loop for (line . code) in refusals
          for function-place = (position-if (lambda (first-line) (<= first-line line))
                                            first-lines
                                            :from-end t)
          when (and function-place
                    (member code *codes-of-checks* :test #'string=)
                    (take-out-line judge function-place line code))
            do (setf is-new t))

    is-new))

(defun list-call-words (judge)
  "The call with i words on the command line is call i + 1."
  (loop for call in (list-calls (judge-draft judge))
        for count from 0
        collect (make-list count :initial-element "a")))

(defun read-number-after (mark text)
  (let ((start (search mark text)))
    (when start
      (parse-integer text :start (+ start (length mark)) :junk-allowed t))))

(defun find-fault-code (text)
  "Such as V0504 from [V0504], or NIL."
  (let ((number (read-number-after "[V" text)))
    (when number
      (let ((start (1+ (search "[V" text))))
        (subseq text start (position #\] text :start start))))))

(defun read-result (outcome)
  "What a run gives, in the words of the model when it can be said in them."
  (let ((code (find-fault-code (outcome-errors outcome)))
        (number (string-trim '(#\Space #\Tab #\Newline #\Return) (outcome-output outcome))))
    (cond
      ((outcome-timed-out outcome) "its time ran out")
      (code (format nil "fault ~a ~d"
                    code
                    (or (read-number-after "main.ves:" (outcome-errors outcome)) 0)))
      ((and (eql (outcome-code outcome) 0)
            (plusp (length number))
            (every #'digit-char-p number))
       (format nil "value ~d" (parse-integer number)))
      (t (format nil "exit ~a and ~a"
                 (outcome-code outcome)
                 (cut-text (outcome-errors outcome) 150))))))

(defun judge-call (judge index outcome)
  "Holds what the run of one call gives against the model."
  (let* ((draft (judge-draft judge))
         (call (nth index (list-calls draft)))
         (wanted (nth index (draft-wanted draft)))
         (got (read-result outcome)))
    (cond
      ((string/= got wanted)
       (push (format nil "call ~d, f~d of ~d, gives ~a and wants ~a"
                     (1+ index) (first call) (second call) got wanted)
             (judge-complaints judge)))
      ((starts-with "fault" wanted) (incf (judge-fault-count judge)))
      (t (incf (judge-value-count judge))))))

(defun find-complaint (judge)
  "What is wrong with the build or the program, or NIL."
  (let ((complaints (reverse (judge-complaints judge))))
    (when complaints
      (join-texts (subseq complaints 0 (min *most-told* (length complaints))) "; "))))

(defun summarize-findings (judge)
  (format nil "~d lines taken out, ~d values and ~d faults right, ~d wrong"
          (hash-table-count (judge-taken-out judge))
          (judge-value-count judge)
          (judge-fault-count judge)
          (length (judge-complaints judge))))
