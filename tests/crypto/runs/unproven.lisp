;;;; Finds in the messages of the compiler, at the proof level Errors, what it has not proven.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :unproven
  (:use :cl)
  (:import-from :ves-base/patterns #:find-match #:find-matches)
  (:export #:list-unproven #:find-unproven-code))

(in-package :unproven)

(defparameter *unproven* "error\\[(V\\d+)\\]: (.+)\\nat stdlib/crypto/(\\S+)")

(defparameter *in-a-copy*
  "(?m)^It is (.+) on line (\\d+) of stdlib/crypto/(\\S+), in the copy")

(defun list-unproven (messages)
  "A line for each place in the library that is not proven."
  (append (loop for (nil code text place) in (find-matches *unproven* messages)
                collect (format nil "~A ~A ~A" place code text))
          (loop for (nil text line file) in (find-matches *in-a-copy* messages)
                collect (format nil "~A:~A ~A" file line text))))

(defun find-unproven-code (messages)
  "The code of the first missing proof, or the words about one in a copy, or nil."
  (second (or (find-match *unproven* messages)
              (find-match *in-a-copy* messages))))

(provide :unproven)
