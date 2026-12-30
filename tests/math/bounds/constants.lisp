;;;; Turns the tables and constants of the library into headers for the checks in C.
(defpackage :library-constants
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:write-header))

(in-package :library-constants)

(defparameter *text-pattern* "(?s)@\\w+ \"\"\".*?\"\"\"")
(defparameter *constant-pattern*
  "(?ms)^    (\\w+): (\\S+(?: \\d+\\])?) = (\\[.*?\\]|-?[0-9][0-9A-Fa-fx_]*)")
(defparameter *number-pattern* "-?0x[0-9A-Fa-f_]+|-?\\d[\\d_]*")

(defparameter *types*
  '(("u64" . "uint64_t") ("i64" . "int64_t") ("u32" . "uint32_t") ("i32" . "int32_t")))

(defun parse-number (text)
  "A number of Ves such as -0x12_34."
  (let* ((is-negative (starts-with "-" text))
         (digits (remove #\_ (if is-negative (subseq text 1) text)))
         (size (if (starts-with "0x" digits)
                   (parse-integer digits :start 2 :radix 16)
                   (parse-integer digits))))
    (if is-negative
        (- size)
        size)))

(defun write-number (number type)
  (format nil "~:[~;-~]0x~(~X~)~:[~;u~]ll"
          (minusp number)
          (abs number)
          (and (not (minusp number)) (starts-with "u" type))))

(defun write-constant (name type value)
  "A line of C, or NIL for a constant of another type and for a table that the compiler works out."
  (let ((name-in-c (cdr (assoc type *types* :test #'string=)))
        (numbers (loop for (digits) in (find-matches *number-pattern* value)
                       collect (write-number (parse-number digits) type))))
    (when (and name-in-c (not (contains "map(" value)))
      (if (starts-with "[" value)
          (format nil "static const ~A ~A[] = { ~{~A~^, ~} };~%" name-in-c name numbers)
          (format nil "static const ~A ~A = ~A;~%" name-in-c name (first numbers))))))

(defun list-constants (text)
  "The lines for all constants of a module that are not in its documentation."
  (loop for (nil name type value) in (find-matches *constant-pattern*
                                                   (replace-matches *text-pattern* text ""))
        for line = (write-constant name (first (find-match "\\w+" type)) value)
        when line
          collect line))

(defun write-header (path sources &key except)
  "Writes the constants of the files in SOURCES, without the one named EXCEPT."
  (let ((lines (loop for source in sources
                     append (list-constants (read-text source)))))
    (write-text path
                (join-texts (if except
                                (remove-if (lambda (line)
                                             (contains (format nil " ~A " except) line))
                                           lines)
                                lines)))))
