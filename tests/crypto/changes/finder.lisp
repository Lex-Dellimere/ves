;;;; What a walk over one module gathers: its changes, and what it has to remember on the way.

(require :tokens (merge-pathnames "tokens.lisp" *load-truename*))
(require :modules (merge-pathnames "modules.lisp" *load-truename*))

(defpackage :finder
  (:use :cl :tokens :modules)
  (:export #:change #:change-kind #:change-start #:change-end #:change-new #:change-line
           #:change-owner #:apply-change #:finder #:make-finder #:finder-module #:finder-path
           #:finder-signatures #:finder-owner #:finder-places #:open-finder #:mark-pattern
           #:is-in-pattern #:is-item-start #:add-change #:list-found))

(in-package :finder)

(defstruct (change (:constructor make-change (kind start end new line owner)))
  "The text from start to end becomes new. owner is the function or value around it."
  kind start end new line owner)

(defstruct finder
  "path is the name of the module. places holds the names that a function may change, patterns the
tokens in the patterns of rows, and starts the first token of each item."
  module path signatures (changes '()) (patterns (make-hash-table)) (starts (make-hash-table))
  (owner "") (places '()))

(defun open-finder (text signatures)
  (let* ((module (read-module text))
         (finder (make-finder :module module
                              :path (name-module text)
                              :signatures signatures)))
    (dolist (item (list-items module))
      (setf (gethash (item-first item) (finder-starts finder)) t))

    finder))

(defun mark-pattern (finder first end)
  (loop for place from first below end
        do (setf (gethash place (finder-patterns finder)) t)))

(defun is-in-pattern (finder place)
  (gethash place (finder-patterns finder)))

(defun is-item-start (finder place)
  (gethash place (finder-starts finder)))

(defun keep-lines (old new)
  "The new text with as many line ends as the old one, so that messages name the same lines."
  (let ((missing (max 0 (- (count #\Newline old) (count #\Newline new)))))
    (concatenate 'string new (make-string missing :initial-element #\Newline))))

(defun add-change (finder kind first last new)
  "Changes the source from one token to another."
  (let* ((module (finder-module finder))
         (old (read-words module first last)))
    (unless (string= old new)
      (push (make-change kind (find-start module first) (find-end module last)
                         (keep-lines old new) (find-line module first) (finder-owner finder))
            (finder-changes finder)))))

(defun apply-change (text change)
  (concatenate 'string
               (subseq text 0 (change-start change))
               (change-new change)
               (subseq text (change-end change))))

(defun describe-result (text change)
  "What the change does to the text, the same for two changes with the same result."
  (let* ((result (apply-change text change))
         (start (or (mismatch text result) (length text)))
         (rest (min (- (length text) start) (- (length result) start)))
         (same-end (- (length result)
                      (or (mismatch result text :from-end t) 0)))
         (tail (min rest same-end)))
    (list start (- (length text) tail) (subseq result start (- (length result) tail)))))

(defun list-found (finder)
  "The changes in the order of their places. Of those with the same result only the first stays."
  (loop with text = (module-text (finder-module finder))
        with seen = (make-hash-table :test #'equal)
        for change in (reverse (finder-changes finder))
        for result = (describe-result text change)
        unless (gethash result seen)
          collect change into kept
        do (setf (gethash result seen) t)
        finally (return (stable-sort kept #'< :key #'change-start))))

(provide :finder)
