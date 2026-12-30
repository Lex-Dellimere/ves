;;;; The doc blocks of a Ves source and the declarations under them, for the pages of reference.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :declarations
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:list-doc-blocks #:find-first-sentence #:find-signature #:is-public))

(in-package :declarations)

(defparameter *doc-block*
  "@(module|type|function|doc) \"\"\"\\n([\\s\\S]*?)\\n\\s*\"\"\"\\n([\\s\\S]*?)(?=\\n\\s*@|$)")

(defun list-doc-blocks (source)
  "Each block as its kind, its text and the code up to the next one."
  (mapcar #'rest (find-matches *doc-block* source)))

(defun join-words (text)
  (join-texts (split-words (replace-matches "\\s+" text " ")) " "))

(defun find-first-sentence (text)
  (let* ((joined (join-words text))
         (found (find-match "^.*?\\.(?=\\s|$)" joined)))
    (if found
        (first found)
        joined)))

(defun find-body (code)
  "Where the body starts: at the first brace outside all brackets."
  (loop with depth = 0
        for letter across code
        for place from 0
        do (case letter
             ((#\( #\[) (incf depth))
             ((#\) #\]) (decf depth)))
        when (and (char= letter #\{) (zerop depth))
          return place
        finally (return (length code))))

(defun find-signature (code)
  "The declaration without its body, on one line."
  (let* ((joined (join-words (subseq code 0 (find-body code))))
         (opened (replace-matches "([(\\[]) " joined #'second))
         (closed (replace-matches ",? ([)\\]])" opened #'second)))
    (string-right-trim " " (cut-ending "$" closed))))

(defun is-public (code)
  "Whether the block after the declaration makes it public."
  (let ((found (find-match "\\$ \\{([^}]*)\\}" code)))
    (and found
         (member "public" (split-words (join-words (second found))) :test #'string=)
         t)))

(provide :declarations)
