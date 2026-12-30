;;;; The steps by which a selection grows, from the word at a place to the whole file.

(defpackage :selections
  (:use :cl :ves-base :ves-base/json :checks :text-places :workspace)
  (:export #:list-selected-ranges #:list-selected-texts #:check-growth))

(in-package :selections)

(defun list-selected-ranges (workspace name position)
  "The smallest one first."
  (let ((chains (ask-file workspace "textDocument/selectionRange"
                          :name name
                          :more (list "positions" (vector position)))))
    (loop for step = (aref chains 0) then (find-json step "parent")
          while (hash-table-p step)
          collect (read-field step "range"))))

(defun list-selected-texts (workspace name mark)
  (let ((text (shown-text workspace name)))
    (mapcar (lambda (range) (cut-range text range))
            (list-selected-ranges workspace name (find-mark text mark)))))

(defun is-before (one other)
  "Whether a position stands before another or at the same place."
  (or (< (position-line one) (position-line other))
      (and (= (position-line one) (position-line other))
           (<= (position-column one) (position-column other)))))

(defun holds-range (outer inner)
  (and (is-before (read-field outer "start") (read-field inner "start"))
       (is-before (read-field inner "end") (read-field outer "end"))))

(defun check-growth (workspace name position)
  "Every step holds the place and the step before it, and the last holds the start of the file."
  (loop with last = (make-range position position)
        for is-first = t then nil
        for range in (list-selected-ranges workspace name position)
        do (check-that (format nil "the step ~A holds ~A" (print-json range) (print-json last))
                       (and (holds-range range last)
                            (or is-first
                                (not (is-same range last)))))
           (setf last range)
        finally (check-same "the start of the last step"
                            (read-field last "start")
                            (make-position 0 0))))
