;;;; Puts the code of a help where it goes.

(defpackage :places
  (:use :cl :ves-base :ves-base/patterns :help-messages :code-lines :guesses)
  (:export #:put-code))

(in-package :places)

(defparameter *gone* "a line that goes")

(defun find-first-word (code)
  (first (find-match "\\A\\w+" (first code))))

(defun put-mark (lines message code)
  "In place of what the message marks."
  (let* ((index (shown-message-line message))
         (line (nth index lines))
         (start (shown-message-column message)))
    (append (subseq lines 0 index)
            (list (join-texts (list (subseq line 0 start)
                                    (join-code code (find-indent line))
                                    (subseq line (+ start (shown-message-width message))))))
            (nthcdr (1+ index) lines))))

(defun put-text (lines near text code)
  "In place of the text on the nearest line that holds it."
  (let* ((indexes (loop for line in lines
                        for index from 0
                        when (contains text line)
                          collect index))
         (index (or (first (stable-sort indexes #'< :key (lambda (index) (abs (- index near)))))
                    (error "no line holds ~A" text)))
         (line (nth index lines)))
    (append (subseq lines 0 index)
            (list (replace-first line text (join-code code (find-indent line))))
            (nthcdr (1+ index) lines))))

(defun put-signature (lines code)
  "In place of the head of the function with that name."
  (let* ((index (find-function lines (find-first-word code)))
         (text (join-texts (nthcdr index lines) (string #\Newline)))
         (body (second (find-match "(?s)\\A.*?\\) = .*?(?= ->| \\{)(.*)\\z" text))))
    (append (subseq lines 0 index)
            (split-text (join-texts (list (join-texts code (string #\Newline)) body))
                        (string #\Newline)))))

(defun put-function (lines code)
  (let ((index (find-function lines (find-first-word code))))
    (replace-lines lines index (find-block-end lines index) code)))

(defun find-held-line (lines message)
  "The reaction that the title names, or the last function above the mark."
  (let ((named (second (find-match "on line (\\d+)(?: can be held up|, so its next)"
                                   (shown-message-title message)))))
    (if named
        (1- (parse-integer named))
        (position-if (lambda (line) (find-match "\\A\\w+\\(" line))
                     lines
                     :end (1+ (shown-message-line message))
                     :from-end t))))

(defun put-behind (lines message code)
  "A $ block goes behind the function or the reaction."
  (let* ((index (find-block-end lines (find-held-line lines message)))
         (line (nth index lines)))
    (append (subseq lines 0 index)
            (list (format nil "~A ~A" line (join-code code (find-indent line))))
            (nthcdr (1+ index) lines))))

(defun put-top (lines code)
  (append code '("") lines))

(defun put-type (lines code)
  "In place of the type with that name, or at the top."
  (let* ((head (first (find-match "\\Atype \\w+" (first code))))
         (pattern (format nil "(?i)\\A~A\\b" head))
         (index (position-if (lambda (line) (find-match pattern line)) lines)))
    (if index
        (put-line lines index code)
        (put-top lines code))))

(defun put-type-and-rest (lines message code)
  "What stands behind an empty line goes to a place of its own."
  (let* ((divide (position "" code :test #'string=))
         (rest (and divide (nthcdr (1+ divide) code))))
    (put-type (if rest
                  (put-code (guess-place lines message rest) lines message rest)
                  lines)
              (subseq code 0 divide))))

(defun put-before (lines near code)
  "Before a line that closes a block it is the last of that block."
  (let* ((line (nth near lines))
         (indent (format nil "~A~:[~;    ~]" (find-indent line)
                         (string= (string-trim " " line) "}"))))
    (insert-line lines near (join-texts (list indent (join-code code indent))))))

(defun put-member (lines code)
  "As the first line of the reactor."
  (let ((index (position-if (lambda (line) (starts-with "reactor " line)) lines))
        (indent "    "))
    (insert-line lines (1+ index) (join-texts (list indent (join-code code indent))))))

(defun put-without (place lines message code)
  "Puts the code, and then takes away the lines that stand behind without."
  (destructuring-bind (whole inner first &optional last)
      (match-whole "(.*) without (\\d+)(?: to (\\d+))?" place)
    (declare (ignore whole))

    (let ((start (1- (parse-integer first)))
          (end (parse-integer (or last first))))
      (remove *gone*
              (put-code inner
                        (loop for line in lines
                              for index from 0
                              collect (if (< (1- start) index end) *gone* line))
                        message
                        code)
              :test #'string=))))

(defun put-at-line (place lines near code)
  "The place is line, or line with a number."
  (let ((number (second (match-whole "line (\\d+)" place))))
    (put-line lines (if number (1- (parse-integer number)) near) code)))

(defun put-code (place lines message code)
  "Gives the lines of the program with the code at the place."
  (let ((near (shown-message-line message)))
    (cond ((starts-with "text " place) (put-text lines near (subseq place 5) code))
          ((contains " without " place) (put-without place lines message code))
          ((starts-with "line" place) (put-at-line place lines near code))
          ((string= place "type") (put-type-and-rest lines message code))
          ((string= place "signature") (put-signature lines code))
          ((string= place "function") (put-function lines code))
          ((string= place "behind") (put-behind lines message code))
          ((string= place "top") (put-top lines code))
          ((string= place "before") (put-before lines near code))
          ((string= place "rest") (put-rest lines near code))
          ((string= place "row") (put-row lines near code))
          ((string= place "member") (put-member lines code))
          ((string= place "mark") (put-mark lines message code))
          (t (error "there is no place ~A" place)))))
