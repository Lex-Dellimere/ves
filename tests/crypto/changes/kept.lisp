;;;; The verdicts of earlier runs, one JSON object a line.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :builds (merge-pathnames "../runs/builds.lisp" *load-truename*))
(require :judge (merge-pathnames "judge.lisp" *load-truename*))

(defpackage :kept
  (:use :cl :ves-base :ves-base/json :judge)
  (:import-from :builds #:work-path)
  (:export #:row #:make-row #:row-verdict #:read-kept #:keep-row #:is-open #:list-catching-names))

(in-package :kept)

(defstruct (row (:constructor make-row (key module tests verdict)))
  "tests marks the test files that the verdict comes from."
  key module tests verdict)

(defun find-kept-path ()
  (work-path "changes.jsonl"))

(defun list-verdict-words (verdict)
  "Names and values without those that are missing."
  (loop for (name value) in `(("code" ,(verdict-code verdict))
                              ("group" ,(verdict-group verdict))
                              ("case" ,(verdict-case verdict))
                              ("size" ,(verdict-size verdict)))
        when value
          append (list name value)))

(defun print-row (row)
  (let ((verdict (row-verdict row)))
    (print-json (apply #'make-json-object
                       "key" (row-key row)
                       "module" (row-module row)
                       "tests" (row-tests row)
                       "result" (verdict-result verdict)
                       "reached" (coerce (verdict-reached verdict) 'vector)
                       (list-verdict-words verdict)))))

(defun parse-row (line)
  (let ((kept (parse-json line)))
    (flet ((find-word (name)
             (values (find-json kept name))))
      (make-row (find-word "key")
                (find-word "module")
                (find-word "tests")
                (make-verdict :result (find-word "result")
                              :code (find-word "code")
                              :group (find-word "group")
                              :case (find-word "case")
                              :size (find-word "size")
                              :reached (coerce (find-word "reached") 'list))))))

(defun read-kept ()
  "A table from the key of a change to its last row."
  (loop with kept = (make-hash-table :test #'equal)
        for line in (when (is-file (find-kept-path))
                      (split-lines (read-text (find-kept-path))))
        for row = (parse-row line)
        do (setf (gethash (row-key row) kept) row)
        finally (return kept)))

(defun keep-row (row)
  (append-text (find-kept-path) (format nil "~A~%" (print-row row))))

(defun is-open (row tests)
  "Whether a change still has to be judged. One that survived is tried again with other tests."
  (or (null row)
      (string= (verdict-result (row-verdict row)) "no group")
      (and (has-survived (row-verdict row))
           (string/= (row-tests row) tests))))

(defun list-catching-names (kept group)
  "The questions of a group that caught a change."
  (loop with names = '()
        for row being the hash-values of kept
        for verdict = (row-verdict row)
        when (and (equal (verdict-group verdict) group) (verdict-case verdict))
          do (pushnew (verdict-case verdict) names :test #'string=)
        finally (return names)))

(provide :kept)
