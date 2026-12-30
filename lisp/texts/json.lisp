;;;; JSON, on top of com.inuoe.jzon.

(defpackage :ves-base/json
  (:use :cl)
  (:export #:parse-json #:print-json #:make-json-object #:find-json))

(in-package :ves-base/json)

(defun parse-json (source)
  "The value of a text or of bytes. An object becomes a hash table by text, a list a vector, false
NIL, true T, null the symbol NULL, and a number with a point a double float."
  (com.inuoe.jzon:parse source))

(defun print-json (value &key is-pretty)
  "The text of such a value. NIL is false, so an empty list is #()."
  (com.inuoe.jzon:stringify value :pretty is-pretty))

(defun make-json-object (&rest names-and-values)
  "A hash table that prints in the order given."
  (let ((object (make-hash-table :test 'equal)))
    (loop for (name value) on names-and-values by #'cddr
          do (setf (gethash name object) value))

    object))

(defun find-json (value &rest steps)
  "Goes from the value to an inner one, by the name in an object and the index in a list.
The second value says whether it is there."
  (dolist (step steps (values value t))
    (cond ((and (hash-table-p value) (nth-value 1 (gethash step value)))
           (setf value (gethash step value)))
          ((and (simple-vector-p value) (integerp step) (< -1 step (length value)))
           (setf value (svref value step)))
          (t
           (return (values nil nil))))))
