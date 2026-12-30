;;;; Reads published files of vectors and writes the picked ones as JSON, one case a line.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :picking
  (:use :cl :ves-base :ves-base/json)
  (:import-from :ves-base/patterns #:replace-matches)
  (:export #:find-word #:find-lowered #:list-tests #:has-passed #:write-value #:write-cases
           #:count-kind #:find-vector-path #:join-present))

(in-package :picking)

(defparameter *folder* (this-folder))

(defun find-vector-path (name)
  "The path of a file below tests/crypto/vectors."
  (join-path *folder* name))

(defun find-word (object name &optional (default ""))
  "What an object holds under a name, or the default if it has no such name."
  (multiple-value-bind (value is-there) (find-json object name)
    (if is-there
        value
        default)))

(defun find-lowered (object name)
  (string-downcase (find-word object name)))

(defun list-tests (path)
  "Pairs of a group and a test of a file with test groups."
  (loop for group across (find-word (parse-json (read-text path)) "testGroups")
        append (loop for test across (find-word group "tests")
                     collect (cons group test))))

(defun has-passed (test)
  "Whether a test of Wycheproof has to succeed."
  (string= (find-word test "result") "valid"))

(defun join-present (&rest words)
  "The words with a space between them, without empty ones."
  (join-texts (remove "" words :test #'string=) " "))

(defun count-kind (counts kind)
  "Counts one more of a kind in a table and gives how many there are."
  (incf (gethash kind counts 0)))

(defun escape-letters (json)
  "Writes each letter outside ASCII by its number, so that the files stay plain."
  (replace-matches "[^\\x00-\\x7F]" json
                   (lambda (match)
                     (format nil "\\u~(~4,'0X~)" (char-code (char (first match) 0))))))

(defun list-members (value indent)
  "The texts of what stands between the brackets of an object or a list."
  (if (hash-table-p value)
      (loop for name being the hash-keys of value using (hash-value member)
            collect (format nil "~A: ~A" (print-json name) (write-value member indent)))
      (loop for member across value
            collect (write-value member indent))))

(defun wrap-members (members opening closing indent)
  "On one line, or each on a line of its own if there is an indent."
  (if (and indent members)
      (let ((break (format nil "~%~A" (make-string indent :initial-element #\Space))))
        (format nil "~A~A~A~A~A" opening break (join-texts members (format nil ",~A" break))
                (subseq break 0 indent) closing))
      (format nil "~A~A~A" opening (join-texts members ", ") closing)))

(defun write-value (value &optional indent)
  "The JSON of a value with a space behind each comma and colon. With an indent, which counts the
spaces of the first inner line, each member has a line of its own."
  (if (or (hash-table-p value) (simple-vector-p value))
      (let ((members (list-members value (and indent (1+ indent)))))
        (if (hash-table-p value)
            (wrap-members members "{" "}" indent)
            (wrap-members members "[" "]" indent)))
      (escape-letters (print-json value))))

(defun write-cases (name cases)
  "Writes a list of objects into a file of the vectors."
  (write-text (find-vector-path name)
              (format nil "[~%~A~%]~%"
                      (join-texts (mapcar #'write-value cases) (format nil ",~%")))))

(provide :picking)
