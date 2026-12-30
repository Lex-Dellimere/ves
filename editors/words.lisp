;;;; Writes the word tables of the editor files from the compiler's word list.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "tables" "settings" "textmate" "word_files")

(defpackage :ves-editors/words
  (:use :cl :ves-base :ves-editors/word-files))

(in-package :ves-editors/words)

(defun main (&key check)
  (let ((names (if check (list-stale-files) (write-word-files))))
    (dolist (name names)
      (print-line "~:[wrote~;stale~] ~A" check name))

    (if (and check names) 1 0)))

(run-driver #'main
            :about "Writes the word tables of the editor files."
            :options '(("--check" :flag nil "write nothing, and name each file that is stale")))
