;;;; Regular expressions, on top of cl-ppcre. (?m), (?s), (?i) and (?x) at the start set the modes.

(defpackage :ves-base/patterns
  (:use :cl)
  (:export #:find-match #:match-whole #:find-matches #:replace-matches #:split-at-matches
           #:quote-pattern))

(in-package :ves-base/patterns)

(defvar *scanners* (make-hash-table :test 'equal :synchronized t)
  "The compiled form of each pattern that came so far.")

(defun find-scanner (pattern)
  (or (gethash pattern *scanners*)
      (setf (gethash pattern *scanners*) (cl-ppcre:create-scanner pattern))))

(defun list-parts (text start end group-starts group-ends)
  "The whole match and then each group, NIL for one that took no part."
  (cons (subseq text start end)
        (loop for group-start across group-starts
              for group-end across group-ends
              collect (and group-start (subseq text group-start group-end)))))

(defun find-match (pattern text)
  "re.search: a list of the first match and its groups, or NIL."
  (multiple-value-bind (start end group-starts group-ends)
      (cl-ppcre:scan (find-scanner pattern) text)
    (when start
      (list-parts text start end group-starts group-ends))))

(defun match-whole (pattern text)
  "re.fullmatch: the same, if the pattern takes the text from its start to its end."
  (find-match (format nil "\\A(?:~A)\\z" pattern) text))

(defun find-matches (pattern text)
  "re.finditer: a list with such a list for each match."
  (let ((matches nil))
    (cl-ppcre:do-scans (start end group-starts group-ends (find-scanner pattern) text)
      (push (list-parts text start end group-starts group-ends) matches))

    (nreverse matches)))

(defun replace-matches (pattern text new)
  "re.sub: new is a text, taken as it is, or a function that gets a match and its groups."
  (cl-ppcre:regex-replace-all (find-scanner pattern) text
                              (if (stringp new)
                                  (constantly new)
                                  (lambda (&rest parts)
                                    (funcall new parts)))
                              :simple-calls t))

(defun split-at-matches (pattern text)
  "re.split without groups: the pieces between the matches, empty ones too."
  (let ((start 0)
        (pieces nil))
    (cl-ppcre:do-matches (match-start match-end (find-scanner pattern) text)
      (push (subseq text start match-start) pieces)
      (setf start match-end))

    (nreverse (cons (subseq text start) pieces))))

(defun quote-pattern (text)
  "re.escape: a pattern for the text itself."
  (cl-ppcre:quote-meta-chars text))
