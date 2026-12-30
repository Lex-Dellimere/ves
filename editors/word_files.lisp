;;;; The files of the editors that hold words of the language, each made from the word tables.

(defpackage :ves-editors/word-files
  (:use :cl :ves-base :ves-base/json :ves-base/patterns
        :ves-editors/tables :ves-editors/settings :ves-editors/textmate)
  (:export #:list-word-files #:list-stale-files #:write-word-files))

(in-package :ves-editors/word-files)

(defparameter *query-file* "tree-sitter-ves/queries/highlights.scm")

(defun find-editor-file (name)
  (project-path "editors" name))

(defun print-file (value)
  (format nil "~A~%" (print-json value :is-pretty t)))

(defun make-table-object (tables)
  (flet ((list-words (words)
           (coerce words 'vector)))
    (make-json-object
     "reserved" (list-words (tables-reserved tables))
     "types" (list-words (tables-types tables))
     "functions" (list-words (tables-functions tables))
     "suffixes" (list-words (tables-suffixes tables))
     "edges" (list-words (tables-edges tables))
     "places" (apply #'make-json-object
                     (loop for (place . words) in (tables-places tables)
                           collect place
                           collect (list-words words))))))

(defun print-header (tables)
  "The C header that the scanner of the grammar reads."
  (let ((words (tables-reserved tables)))
    (format nil "static const char *const reserved_words[] = {~%~
                 ~{    \"~A\",~%~}~
                 };~2%~
                 enum {~%~
                 ~{    RESERVED_~A,~%~}~
                 ~4TRESERVED_COUNT,~%~
                 ~4TLONGEST_RESERVED = ~D,~%~
                 };~%"
            words words (reduce #'max (mapcar #'length words)))))

(defun fill-lines (words width)
  "The words in quotes, in lines that end once they are about this wide."
  (let ((lines (list "")))
    (dolist (word words)
      (when (> (+ (length (first lines)) (length word)) width)
        (push "" lines))

      (setf (first lines) (format nil "~A \"~A\"" (first lines) word)))

    (reverse lines)))

(defun print-query (tables)
  "The colour query, with the library functions in the patterns that name them."
  (let ((listed (format nil "~{   ~A~^~%~}" (fill-lines (tables-functions tables) 90))))
    (replace-matches "(any-of\\? @[\\w.]+\\n)(?:\\s*\"\\w+\")+"
                     (read-text (find-editor-file *query-file*))
                     (lambda (found)
                       (concatenate 'string (second found) listed)))))

(defun print-emacs-words (tables)
  (format nil ";;; ves-words.el --- The words of Ves  -*- lexical-binding: t; -*-~%~
               ;;; Code:~2%~
               (defconst ves-words-functions~%~
               ~2T'(~{\"~A\"~^~%    ~})~%~
               ~2T\"The library functions that need no module.\")~2%~
               (provide 'ves-words)~%~
               ;;; ves-words.el ends here~%"
          (tables-functions tables)))

(defun list-word-files ()
  "The name of each file below editors/ and the text it has to hold."
  (let ((tables (read-tables)))
    (list (cons "tree-sitter-ves/words.json" (print-file (make-table-object tables)))
          (cons "tree-sitter-ves/src/reserved_words.h" (print-header tables))
          (cons *query-file* (print-query tables))
          (cons "vscode/syntaxes/ves.tmLanguage.json" (print-file (make-grammar tables)))
          (cons "vscode/language-configuration.json" (print-file (make-settings)))
          (cons "emacs/ves-words.el" (print-emacs-words tables)))))

(defun list-stale-files ()
  "The names of the files that do not hold what the word tables give."
  (loop for (name . text) in (list-word-files)
        for path = (find-editor-file name)
        unless (and (is-file path) (string= text (read-text path)))
          collect name))

(defun write-word-files ()
  "Writes every file and gives their names."
  (loop for (name . text) in (list-word-files)
        do (write-text (find-editor-file name) text)
        collect name))
