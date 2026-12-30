;;;; Reads the published vector files in vectors/ that are plain text.

(require :octets (merge-pathnames "models/octets.lisp" *load-truename*))

(defpackage :vectors
  (:use :cl :octets)
  (:export #:find-blocks #:find-nist-blocks #:find-field #:find-octets #:find-all-octets))

(in-package :vectors)

(defparameter *folder* (merge-pathnames "vectors/" *load-truename*))

(defun trim-blanks (text)
  (string-trim '(#\Space #\Tab #\Return) text))

(defun read-lines (name)
  "The lines of a file, without blanks at their ends."
  (with-open-file (file (merge-pathnames name *folder*))
    (loop for line = (read-line file nil)
          while line
          collect (trim-blanks line))))

(defun split-field (text)
  "The name and the value around the first equals sign, or nil when there is none."
  (let ((place (position #\= text)))
    (when place
      (cons (trim-blanks (subseq text 0 place))
            (trim-blanks (subseq text (1+ place)))))))

(defun starts-with (character line)
  (and (plusp (length line)) (char= (char line 0) character)))

(defun read-section (line)
  "The fields that a line in brackets gives to each block below it."
  (let* ((title (string-trim "[]" line))
         (field (split-field title)))
    (cons (cons "section" title)
          (when field
            (list field)))))

(defun find-blocks (name)
  "The blocks of a file as lists of names and values. A field named section holds the last line in
brackets above the block."
  (let ((shared '())
        (block '())
        (blocks '()))
    (flet ((end-block ()
             (when block
               (push (append (reverse block) shared) blocks)
               (setf block '()))))
      (dolist (line (read-lines name))
        (cond ((zerop (length line)) (end-block))
              ((starts-with #\# line))
              ((starts-with #\[ line) (setf shared (read-section line)))
              ((split-field line) (push (split-field line) block))))

      (end-block))

    (nreverse blocks)))

(defun find-nist-blocks (name)
  (find-blocks (format nil "nist/~A" name)))

(defun find-field (block name)
  "The text of the first value with this name, or nil."
  (cdr (assoc name block :test #'string=)))

(defun find-octets (block name)
  (parse-hex (find-field block name)))

(defun find-all-octets (block name)
  "The bytes of each value with this name."
  (loop for (other . value) in block
        when (string= name other)
          collect (parse-hex value)))

(provide :vectors)
