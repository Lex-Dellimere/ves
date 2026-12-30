;;;; The functions that functions_fixed.txt lists.
(defpackage :fixed-functions
  (:use :cl :ves-base)
  (:export #:row-lists #:row-name #:row-program #:row-takes-all #:select-rows))

(in-package :fixed-functions)

(defparameter *list* (join-path (this-folder) "functions_fixed.txt"))

(defstruct row
  "The name in the oracle, the test program that holds the function, whether each run takes every
input, and the names of the lists of hard inputs."
  name
  program
  takes-all
  lists)

(defun read-row (line)
  (destructuring-bind (name program kind &rest lists) (split-words line)
    (make-row :name name :program program :takes-all (string= kind "all") :lists lists)))

(defun select-rows (words)
  "The rows that WORDS name, or all if there are none."
  (loop for line in (split-lines (read-text *list*))
        for name = (first (split-words line))
        when (and name
                  (not (starts-with "#" line))
                  (or (null words) (member name words :test #'string=)))
          collect (read-row line)))
