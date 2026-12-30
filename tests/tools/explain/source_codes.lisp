;;;; The error codes that the source of the compiler can print.

(defpackage :source-codes
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:list-source-codes))

(in-package :source-codes)

(defparameter *definition* "(?m)^    ([a-z_0-9]+)\\(")
(defparameter *call* "(?:\\b([A-Z][A-Za-z0-9]*)::)?\\b([a-z_0-9]+)\\(")
(defparameter *chosen-code* "\\bcode: u16 = when\\b[^{]*\\{")

(defstruct source
  "Module is the last part of the name of its module."
  path
  text
  module)

(defstruct place
  "Where a match ends in the text, and its groups."
  end
  groups)

(defun read-source (path)
  (let* ((text (read-text path))
         (module (second (find-match "(?m)^module ([A-Za-z0-9:]+) \\{" text))))
    (make-source :path path
                 :text text
                 :module (if module (first (last (split-text module "::"))) ""))))

(defun list-sources (folder)
  (loop for name in (list-files folder :pattern "*.ves" :is-deep t)
        collect (read-source (join-path folder name))))

(defun find-places (pattern text)
  (let ((places '()))
    (cl-ppcre:do-scans (start end starts ends pattern text (reverse places))
      (push (make-place :end end
                        :groups (loop for from across starts
                                      for to across ends
                                      collect (and from (subseq text from to))))
            places))))

;;; Arguments

(defun find-argument-ends (text start)
  "The commas between the arguments that begin there, and the closing bracket, as indexes."
  (loop with depth = 1
        with is-quoted = nil
        for index from start
        for letter = (char text index)
        do (cond (is-quoted (setf is-quoted (char/= letter #\")))
                 ((char= letter #\") (setf is-quoted t))
                 ((find letter "([{") (incf depth))
                 ((find letter ")]}") (decf depth)))
        when (or (zerop depth)
                 (and (= depth 1) (not is-quoted) (char= letter #\,)))
          collect index
        until (zerop depth)))

(defun read-arguments (text start)
  "The arguments of the call or the definition whose opening bracket stands just before."
  (loop for from = start then (1+ end)
        for end in (find-argument-ends text start)
        collect (string-trim '(#\Space #\Newline) (subseq text from end))))

(defun read-number (text)
  "NIL for all that is no plain number."
  (and (match-whole "\\d+" text)
       (parse-integer text)))

;;; Functions that take a code

(defun is-code-parameter (function parameter)
  (destructuring-bind (&optional whole name type)
      (match-whole "(?:change |copy |take )?([a-z_0-9]+): (u16|u64)" parameter)
    (and whole
         (or (string= name "code") (ends-with "_code" name))
         (or (string= type "u16") (string= function "fault_when")))))

(defun list-code-places (function parameters)
  "Which arguments of the function are codes, counted from 0."
  (loop for parameter in parameters
        for index from 0
        when (is-code-parameter function parameter)
          collect index))

(defun find-takers (sources)
  "Maps the module or the path of a file, with the name of a function, to the places of its codes."
  (let ((takers (make-hash-table :test 'equal)))
    (dolist (source sources)
      (dolist (definition (find-places *definition* (source-text source)))
        (let* ((name (first (place-groups definition)))
               (arguments (read-arguments (source-text source) (place-end definition))))
          (dolist (index (list-code-places name arguments))
            (pushnew index (gethash (list (source-module source) name) takers))
            (pushnew index (gethash (list (source-path source) name) takers))))))

    takers))

;;; Codes

(defun list-given-codes (source takers)
  "The codes that stand in the calls of a file."
  (loop for call in (find-places *call* (source-text source))
        for (module name) = (place-groups call)
        for places = (gethash (list (or module (source-path source)) name) takers)
        when places
          append (loop with arguments = (read-arguments (source-text source) (place-end call))
                       for index in places
                       for code = (read-number (or (nth index arguments) ""))
                       when code
                         collect code)))

(defun list-chosen-codes (source)
  "The codes in the rows of a when that chooses one."
  (loop for choice in (find-places *chosen-code* (source-text source))
        append (loop for part in (read-arguments (source-text source) (place-end choice))
                     append (loop for (nil number) in (find-matches "-> (\\d+)" part)
                                  collect (parse-integer number)))))

(defun list-source-codes (&rest folders)
  (let* ((sources (mapcan #'list-sources folders))
         (takers (find-takers sources))
         (codes (loop for source in sources
                      append (list-given-codes source takers)
                      append (list-chosen-codes source))))
    (sort (remove-duplicates (remove-if (lambda (code) (< code 100)) codes)) #'<)))
