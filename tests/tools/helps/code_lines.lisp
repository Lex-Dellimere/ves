;;;; Puts lines of code into the lines of a program. Lines count from 0, and code of several lines
;;;; stands as one line of the program after it.

(defpackage :code-lines
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:find-indent #:join-code #:opens-block #:find-block-end #:find-function
           #:insert-line #:replace-lines #:replace-first #:put-line #:put-row #:put-rest))

(in-package :code-lines)

(defun find-indent (line)
  (first (find-match "\\A\\s*" line)))

(defun join-code (code indent)
  "The code as one text, with the indent before each line but the first."
  (format nil "~A~{~%~A~}"
          (first code)
          (loop for line in (rest code)
                collect (if (string= line "") line (join-texts (list indent line))))))

(defun count-depth (text)
  (- (count #\{ text) (count #\} text)))

(defun opens-block (code)
  (plusp (loop for line in code sum (count-depth line))))

(defun find-block-end (lines start)
  "The last line of what starts at a line. It is that line, but for one that opens a block."
  (loop with depth = 0
        for line in (nthcdr start lines)
        for index from start
        do (incf depth (count-depth line))
        when (<= depth 0)
          return index
        finally (return start)))

(defun find-function (lines name)
  (or (position-if (lambda (line) (starts-with (format nil "~A(" name) line)) lines)
      (error "there is no function ~A" name)))

(defun insert-line (lines index line)
  (append (subseq lines 0 index) (list line) (nthcdr index lines)))

(defun replace-lines (lines first last code)
  (let ((indent (find-indent (nth first lines))))
    (append (subseq lines 0 first)
            (list (join-texts (list indent (join-code code indent))))
            (nthcdr (1+ last) lines))))

(defun replace-first (text old new)
  (let ((place (search old text)))
    (join-texts (list (subseq text 0 place) new (subseq text (+ place (length old)))))))

(defun put-line (lines index code)
  "In place of the line, and of the block that it opens when the code opens none itself."
  (replace-lines lines index (if (opens-block code) index (find-block-end lines index)) code))

(defun put-row (lines index code)
  "As the last row of the block that the line opens."
  (let ((indent (format nil "~A    " (find-indent (nth index lines)))))
    (insert-line lines
                 (find-block-end lines index)
                 (join-texts (list indent (join-code code indent))))))

(defun put-rest (lines index code)
  "In place of the line and of all behind it in its block."
  (let* ((indent (find-indent (nth index lines)))
         (after (position-if-not (lambda (line) (or (starts-with indent line) (string= line "")))
                                 lines
                                 :start (1+ index))))
    (replace-lines lines index (1- (or after (length lines))) code)))
