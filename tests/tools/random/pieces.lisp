;;;; Pieces of a random program: rows of its text, and the same work done here on the values.

(defpackage :pieces
  (:use :cl :ves-base)
  (:export #:piece #:make-piece #:piece-rows #:piece-action
           #:write-row #:make-row-piece #:indent-rows #:join-pieces #:wrap-rows #:wrap-number
           #:draw-pieces #:is-head-of-block #:make-choice-piece #:do-piece #:join-lines
           #:add-empty-row))

(in-package :pieces)

(defstruct piece
  "The action takes the state of the program."
  (rows '())
  action)

(defun do-piece (piece state)
  (funcall (piece-action piece) state))

(defun write-row (control &rest arguments)
  (apply #'format nil control arguments))

(defun make-row-piece (row action)
  (make-piece :rows (list row) :action action))

(defun wrap-number (number)
  "The number as it fits into 32 bits."
  (ldb (byte 32 0) number))

;;; Rows

(defun indent-rows (rows &optional (levels 1))
  "Empty rows stay empty."
  (loop with margin = (make-string (* 4 levels) :initial-element #\Space)
        for row in rows
        collect (if (string= row "")
                    row
                    (join-texts (list margin row)))))

(defun wrap-rows (head rows)
  "A block with the rows inside its braces."
  (append (list (write-row "~A {" head))
          (indent-rows rows)
          (list "}")))

(defun join-lines (rows)
  "The rows as lines of a text."
  (format nil "~{~A~%~}" rows))

(defun is-head-of-block (row)
  (or (starts-with "for" row)
      (starts-with "when" row)))

(defun drop-last-empty-rows (rows)
  (let ((last (position "" rows :test #'string/= :from-end t)))
    (subseq rows 0 (if last (1+ last) 0))))

;;; Pieces of other pieces

(defun add-empty-row (piece)
  (make-piece :rows (append (piece-rows piece) '(""))
              :action (piece-action piece)))

(defun join-pieces (pieces &key (needs-gap (constantly nil)))
  "The pieces one after the other, with an empty row behind each that needs a gap."
  (make-piece :rows (drop-last-empty-rows
                     (loop for piece in pieces
                           append (piece-rows piece)
                           when (funcall needs-gap piece)
                             collect ""))
              :action (lambda (state)
                        (dolist (piece pieces)
                          (do-piece piece state)))))

(defun draw-pieces (count function &rest options)
  "Calls the function so many times and joins what it gives."
  (apply #'join-pieces (loop repeat count collect (funcall function)) options))

(defun make-choice-piece (head branches choose)
  "A when with a pattern and a piece for each branch. Choose gives the number of the branch for a
state."
  (make-piece :rows (wrap-rows head
                               (loop for (pattern piece) in branches
                                     append (wrap-rows (write-row "~A ->" pattern)
                                                       (piece-rows piece))))
              :action (lambda (state)
                        (do-piece (second (nth (funcall choose state) branches)) state))))
