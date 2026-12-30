;;;; Takes a message of the compiler apart: its mark, and each help with the code below it.

(defpackage :help-messages
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:read-first-message #:shown-message-code #:shown-message-title #:shown-message-line
           #:shown-message-column #:shown-message-width #:shown-message-notes #:list-helps
           #:help-line #:help-code))

(in-package :help-messages)

(defparameter *form*
  "(?m)^~A\\[(V\\d+)\\]: (.*)\\nat src/main\\.ves:(\\d+)\\n(.*)\\n( *)(\\^+)\\n([\\s\\S]*)\\z")

(defparameter *next-message* "(?m)^(?:error|warning)\\[V|^\\d+ more message")

(defconstant +margin+ 4)

(defstruct shown-message
  "Line and column count from 0. Notes are the lines below the mark."
  code
  title
  line
  column
  width
  notes)

(defstruct help
  "Code holds the lines below the help, without their margin."
  line
  (code '()))

(defun cut-at-next-message (text)
  (let ((place (cl-ppcre:scan *next-message* text)))
    (subseq text 0 place)))

(defun read-message-of (kind printed)
  (destructuring-bind (&optional whole code title line source gap marks rest)
      (find-match (format nil *form* kind) printed)
    (declare (ignore source))

    (when whole
      (make-shown-message :code code
                    :title title
                    :line (1- (parse-integer line))
                    :column (- (length gap) +margin+)
                    :width (length marks)
                    :notes (split-text (string-right-trim '(#\Newline) (cut-at-next-message rest))
                                       (string #\Newline))))))

(defun read-first-message (printed)
  "The first error, or the first warning when there is no error."
  (or (read-message-of "error" printed)
      (read-message-of "warning" printed)))

(defun list-helps (notes)
  (let ((helps '()))
    (dolist (line notes)
      (cond ((starts-with "help: " line)
             (push (make-help :line line) helps))
            ((and helps (or (starts-with "    " line) (string= line "")))
             (push (subseq line (min +margin+ (length line)))
                   (help-code (first helps))))))

    (dolist (help helps)
      (setf (help-code help) (reverse (help-code help))))

    (reverse helps)))
