;;;; Holds the calls of the service back until many wait, and then most of the answers to them until
;;;; the service asks for memory. An answer to an old call so comes before that memory.

(defpackage :lateness
  (:use :cl :ves-base)
  (:export #:lateness #:make-lateness #:lets-in #:keep-answer #:take-answers))

(in-package :lateness)

(defconstant +many-calls+ 30)
(defconstant +early-ends+ 5 "How many answers go out before the rest is held back.")
(defconstant +end-size+ 6 "The size of an answer W01#.. that a program has ended.")

(defstruct lateness
  "Taken is how many bytes of the answers have gone out."
  (answers (encode-text ""))
  (taken 0)
  has-calls
  is-over)

(defun find-places (part bytes)
  "Where the text begins in the bytes."
  (loop with wanted = (encode-text part)
        for place = (search wanted bytes) then (search wanted bytes :start2 (1+ place))
        while place
        collect place))

(defun lets-in (lateness bytes)
  "Whether the board gets the bytes that wait for it."
  (when (>= (length (find-places "?" bytes)) +many-calls+)
    (setf (lateness-has-calls lateness) t))

  (when (and (lateness-has-calls lateness) (find-places "m2" bytes))
    (setf (lateness-is-over lateness) t))

  (lateness-has-calls lateness))

(defun keep-answer (lateness packet)
  (setf (lateness-answers lateness)
        (concatenate '(vector (unsigned-byte 8)) (lateness-answers lateness) packet)))

(defun find-last-early-end (answers)
  "The place behind the last answer that may go out early, or NIL while there are fewer."
  (let ((ends (loop for place in (find-places "W01#" answers)
                    for end = (+ place +end-size+)
                    when (<= end (length answers))
                      collect end)))
    (nth (1- +early-ends+) ends)))

(defun find-limit (lateness)
  (let ((answers (lateness-answers lateness)))
    (or (and (not (lateness-is-over lateness))
             (find-last-early-end answers))
        (length answers))))

(defun take-answers (lateness)
  "The bytes that go to the service at this moment."
  (let ((start (lateness-taken lateness))
        (end (max (lateness-taken lateness) (find-limit lateness))))
    (setf (lateness-taken lateness) end)

    (subseq (lateness-answers lateness) start end)))
