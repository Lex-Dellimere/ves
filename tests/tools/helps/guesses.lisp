;;;; Tells by the form of the code in a help where it goes, in the words of helps_as_code.cases.

(defpackage :guesses
  (:use :cl :ves-base :ves-base/patterns :help-messages)
  (:export #:guess-place))

(in-package :guesses)

(defparameter *signature* "(?s)\\A\\w+\\(.*\\) = [^{}]*\\z")
(defparameter *whole-function* "(?s)\\A\\w+\\(.*\\) = [^\\n]*\\{\\n.*\\}\\z")
(defparameter *kept-row* "(?m)^ *(?:true|Some\\(\\w+\\)|Done\\(_\\)|[\\w.]+\\.\\.[\\w.]+) -> (.*)$")
(defparameter *declaration* "\\A(?:var |owns )?(\\w+)(?:: | = )")

(defun is-signature (text)
  (and (find-match *signature* text)
       (not (contains "->" text))))

(defun name-line (index)
  (format nil "line ~D" (1+ index)))

(defun find-kept-value (code)
  "What stands in the row of a when that goes on with the value."
  (and (starts-with "when " (first code))
       (second (find-match *kept-row* (join-texts code (string #\Newline))))))

(defun find-line-for-var (lines text)
  "The last line that is the code but for var."
  (position-if (lambda (line) (string= (format nil "var ~A" (string-trim " " line)) text))
               lines
               :from-end t))

(defun find-nearest-declaration (lines name near)
  (let ((pattern (format nil "\\A *(?:var |owns )?~A\\b(?::| =)" name)))
    (loop with best = nil
          for line in lines
          for index from 0
          when (and (find-match pattern line)
                    (or (null best) (< (abs (- index near)) (abs (- best near)))))
            do (setf best index)
          finally (return best))))

(defun guess-declared-place (lines message name)
  "The line that is marked, or the nearest that declares the name."
  (let* ((near (shown-message-line message))
         (marked (string-trim " " (nth near lines)))
         (found (find-nearest-declaration lines name near)))
    (if (or (null found)
            (find-match (format nil "\\A(?:var |owns )?~A\\b" name) marked))
        "line"
        (name-line found))))

(defun has-same-head (one two)
  "Compares what stands before the first bracket."
  (string-equal (first (split-text one "(")) (first (split-text two "("))))

(defun guess-line-or-mark (lines message code)
  (let* ((marked (string-trim " " (nth (shown-message-line message) lines)))
         (kept (find-kept-value code))
         (name (second (find-match *declaration* (first code)))))
    (cond ((or (equal marked (first code))
               (equal marked (first (last code)))
               (equal marked kept))
           "line")
          ((and kept (contains kept marked)) (format nil "text ~A" kept))
          (name (guess-declared-place lines message name))
          ((has-same-head (first code) marked) "line")
          (t "mark"))))

(defun guess-place (lines message code)
  (let* ((text (join-texts code (string #\Newline)))
         (var-line (find-line-for-var lines text)))
    (cond ((starts-with "type " text) "type")
          ((starts-with "$ {" text) "behind")
          ((is-signature text) "signature")
          ((find-match *whole-function* text) "function")
          ((string= (shown-message-code message) "V0302") "row")
          (var-line (name-line var-line))
          (t (guess-line-or-mark lines message code)))))
