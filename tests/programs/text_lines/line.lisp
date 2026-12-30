;;;; A line of text with a limit of characters.

(defpackage :bounded-line
  (:use :cl)
  (:export #:make-line #:line-text #:add-text #:add-number))

(in-package :bounded-line)

(defstruct line
  size
  (text ""))

(defun add-text (line text)
  "Keeps what fits."
  (let ((joined (concatenate 'string (line-text line) text)))
    (setf (line-text line) (subseq joined 0 (min (length joined) (line-size line))))))

(defun add-number (line text)
  "Adds the whole number, or fills the line with # if it does not fit."
  (let ((free (- (line-size line) (length (line-text line)))))
    (setf (line-text line)
          (concatenate 'string
                       (line-text line)
                       (if (<= (length text) free)
                           text
                           (make-string free :initial-element #\#))))))
