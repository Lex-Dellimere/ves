;;;; What the functions of fields.lisp give for their arguments.

(defpackage :fields-model
  (:use :cl :word-model :fields-nodes)
  (:import-from :numbers-model #:limit-number #:divide-toward-zero #:find-remainder)
  (:export #:work-out-fold))

(in-package :fields-model)

(defun shift-right (number distance)
  (ash number (- distance)))

(defparameter *operations*
  (list (cons "+" #'+) (cons "-" #'-) (cons "*" #'*)
        (cons "&" #'logand) (cons "|" #'logior) (cons "^" #'logxor)
        (cons "+%" #'+) (cons "-%" #'-) (cons "*%" #'*)
        (cons "+|" #'+) (cons "-|" #'-) (cons "*|" #'*)
        (cons "<<" #'ash) (cons ">>" #'shift-right)))

(defparameter *held-signs* '("+|" "-|" "*|"))

(defun apply-sign (sign one two)
  (funcall (cdr (assoc sign *operations* :test #'string=)) one two))

(defun are-all-true (outcomes)
  (every #'identity outcomes))

(defun is-any-true (outcomes)
  (some #'identity outcomes))

(defun work-out-choice (parts known)
  (destructuring-bind (join tests yes no) parts
    (let* ((outcomes (loop for test in tests
                           collect (work-out-node test known)))
           (holds (join-parts join outcomes #'are-all-true #'is-any-true)))
      (work-out-node (if holds yes no) known))))

(defun work-out-turn (type parts known)
  (destructuring-bind (value by first-sign second-sign) parts
    (declare (ignore second-sign))

    (let* ((number (work-out-node value known))
           (distance (work-out-node by known))
           (back (- (find-width type) distance))
           (up (if (string= first-sign "<<") distance back))
           (down (if (string= first-sign "<<") back distance)))
      (cut-number (logior (ash number up) (shift-right number down)) type))))

(defun work-out-pair (form type sign one two)
  (ecase form
    (:exact (cut-number (apply-sign sign one two) type))
    (:extreme (if (string= sign "min") (min one two) (max one two)))
    (:divide (if (string= sign "%") (find-remainder one two) (divide-toward-zero one two)))
    (:operation (if (member sign *held-signs* :test #'string=)
                    (hold-number (apply-sign sign one two) type)
                    (cut-number (apply-sign sign one two) type)))))

(defun work-out-node (node known)
  (let ((type (node-type node))
        (parts (node-parts node)))
    (flet ((find-part (part)
             (work-out-node part known)))
      (case (node-form node)
        (:name (gethash (find-node-name node) known))
        (:number (find-number node))
        (:wrap (cut-number (find-part (first parts)) type))
        (:clamp (hold-number (find-part (first parts)) type))
        (:range (destructuring-bind (low high inner) parts
                  (limit-number (find-part inner) low high)))
        (:test (destructuring-bind (sign left right) parts
                 (compare-numbers sign (find-part left) (find-part right))))
        (:choose (work-out-choice parts known))
        (:turn (work-out-turn type parts known))
        (t (destructuring-bind (sign left right) parts
             (work-out-pair (node-form node) type sign (find-part left) (find-part right))))))))

(defun find-argument-place (numbers index)
  (+ (nth (mod index 3) numbers)
     (if (> index 2) index 0)))

(defun make-known (parameters numbers)
  "The names of a function at its start, each with its argument."
  (let ((known (make-hash-table :test #'equal)))
    (loop for parameter in parameters
          for index from 0
          for place = (find-argument-place numbers index)
          do (setf (gethash (find-node-name parameter) known)
                   (cut-number (aref *samples* (mod place 32)) (node-type parameter))))

    known))

(defun add-up-results (results known)
  (let ((total 0))
    (dolist (returned results total)
      (let* ((value (gethash (find-node-name (returned-node returned)) known))
             (narrow (returned-narrow returned))
             (kept (if narrow (cut-number value narrow) value)))
        (setf total (cut-number (+ (* total 31) (cut-number kept "u64")) "u64"))))))

(defun work-out-result (function numbers shape)
  (let ((known (make-known (random-function-parameters function) numbers)))
    (dolist (assignment (random-function-steps function))
      (setf (gethash (find-node-name (assignment-target assignment)) known)
            (work-out-node (assignment-value assignment) known)))

    (let ((total (add-up-results (random-function-results function) known)))
      (if (string= shape "secret")
          (logxor total (cut-number (gethash "p0" known) "u64") 5)
          total))))

(defun work-out-fold (function shape)
  "The number that the program logs for a function, over all places of its arguments."
  (let ((total 7))
    (dolist (row *place-rows* total)
      (loop for index below 32
            for numbers = (funcall (place-row-find-numbers row) index)
            for result = (work-out-result function numbers shape)
            do (setf total (cut-number (+ (* total *factor*) result) "u64"))))))
