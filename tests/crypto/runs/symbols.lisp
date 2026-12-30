;;;; The functions of a program and their addresses.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :symbols
  (:use :cl)
  (:import-from :ves-base #:run-program #:outcome-output #:split-lines #:split-words)
  (:export #:read-symbols #:symbol-addresses #:find-symbol-index #:find-function-name
           #:find-addresses #:symbol-names))

(in-package :symbols)

(defstruct (symbols (:conc-name symbol-))
  "Two vectors in the order of the addresses."
  addresses names)

(defun clear-lowest-bit (address)
  "The lowest bit only marks Thumb code."
  (logandc2 address 1))

(defun read-symbols (program)
  (let ((rows (loop for line in (split-lines
                                 (outcome-output (run-program (list "nm" "-n" program))))
                    for words = (split-words line)
                    when (= (length words) 3)
                      collect words)))
    (make-symbols :addresses (map 'vector
                                  (lambda (row)
                                    (clear-lowest-bit (parse-integer (first row) :radix 16)))
                                  rows)
                  :names (map 'vector #'third rows))))

(defun find-symbol-index (symbols place)
  "The index of the last symbol that starts at the place or below, or nil."
  (let* ((addresses (symbol-addresses symbols))
         (low 0)
         (high (length addresses)))
    (loop while (< low high)
          do (let ((middle (floor (+ low high) 2)))
               (if (<= (aref addresses middle) place)
                   (setf low (1+ middle))
                   (setf high middle))))

    (when (plusp low)
      (1- low))))

(defun find-function-name (symbols place)
  (let ((index (find-symbol-index symbols place)))
    (if index
        (aref (symbol-names symbols) index)
        "?")))

(defun find-addresses (symbols name)
  "All of them, since several functions may share a name."
  (loop for address across (symbol-addresses symbols)
        for other across (symbol-names symbols)
        when (string= name other)
          collect address))

(provide :symbols)
