;;;; Writes docs/crypto_reference.md from the sources, or compares the two with --check.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :declarations (merge-pathnames "runs/declarations.lisp" *load-truename*))

(defpackage :reference
  (:use :cl :ves-base :ves-base/patterns :declarations))

(in-package :reference)

(defparameter *head* "# Reference of the crypto library

Written by `tests/crypto/reference.lisp` from the sources. The [guide](crypto.md) says which module
to choose. The building blocks in `Crypto::Parts` are left out, since a program has no need of them.
")

(defun find-page ()
  (project-path "docs/crypto_reference.md"))

(defun write-entry (kind text code)
  (let ((signature (find-signature code)))
    (format nil "- `~A`: ~A"
            (if (string= kind "function")
                signature
                (first (split-at-matches " = " signature)))
            (find-first-sentence text))))

(defun write-title (source text)
  (let ((name (second (find-match "(?:^|\\n)module (\\S+)" source))))
    (format nil "## ~A~2%~A~2%"
            (if (starts-with "Crypto::" name)
                (subseq name (length "Crypto::"))
                name)
            (find-first-sentence text))))

(defun write-section (path)
  "The part of the page about a module, or nil if nothing in it is public."
  (loop with source = (read-text path)
        with title = ""
        for (kind text code) in (list-doc-blocks source)
        if (string= kind "module")
          do (setf title (write-title source text))
        else if (is-public code)
          collect (write-entry kind text code) into entries
        finally (return (when entries
                          (format nil "~A~{~A~%~}" title entries)))))

(defun list-modules ()
  "The modules that a program may use, those of chips last."
  (loop for folder in '("stdlib/crypto" "stdlib/crypto/units")
        append (loop for name in (sort (list-files (project-path folder) :pattern "*.ves")
                                       #'string<)
                     collect (join-path (project-path folder) name))))

(defun write-page ()
  (format nil "~A~%~{~A~^~%~}" *head* (remove nil (mapcar #'write-section (list-modules)))))

(defun check-page ()
  (cond ((and (is-file (find-page))
              (string= (read-text (find-page)) (write-page)))
         (print-line "the reference matches the sources")
         0)
        (t (print-line "run tests/crypto/reference.lisp")
           1)))

(defun main (&key check)
  (cond (check (check-page))
        (t (write-text (find-page) (write-page))
           0)))

(run-driver #'main
            :about "Writes docs/crypto_reference.md from the sources."
            :options '(("--check" :flag nil "only compares the page with the sources")))
