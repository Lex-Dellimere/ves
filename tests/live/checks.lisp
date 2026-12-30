;;;; What a test asks of a value, and how a difference is told.

(defpackage :checks
  (:use :cl :ves-base :ves-base/json)
  (:export #:is-same #:check-same #:check-same-set #:check-that #:check-parts #:check-each #:await
           #:read-field #:read-fields #:make-point #:make-place #:describe-value))

(in-package :checks)

(defconstant +most-told+ 600)

(defun has-same-entries (one two)
  (and (= (hash-table-count one) (hash-table-count two))
       (loop for name being the hash-keys of one using (hash-value value)
             always (multiple-value-bind (other is-there) (gethash name two)
                      (and is-there (is-same value other))))))

(defun is-same (one two)
  "Compares values of JSON, and lists of them."
  (cond ((and (hash-table-p one) (hash-table-p two))
         (has-same-entries one two))
        ((and (simple-vector-p one) (simple-vector-p two))
         (and (= (length one) (length two))
              (every #'is-same one two)))
        ((and (consp one) (consp two))
         (and (is-same (car one) (car two))
              (is-same (cdr one) (cdr two))))
        (t (equal one two))))

(defun describe-value (value)
  (cut-text (typecase value
              ((or hash-table simple-vector) (print-json value))
              (cons (format nil "(~{~A~^ ~})" (mapcar #'describe-value value)))
              (t (prin1-to-string value)))
            +most-told+))

(defun check-same (what found wanted)
  (unless (is-same found wanted)
    (error "~A: found ~A, wanted ~A" what (describe-value found) (describe-value wanted))))

(defun check-same-set (what found wanted)
  "The order does not count, nor how often something is there."
  (check-same (format nil "~A that nobody wants" what)
              (set-difference found wanted :test #'is-same)
              '())
  (check-same (format nil "~A that are missing" what)
              (set-difference wanted found :test #'is-same)
              '()))

(defun check-that (what is-so)
  (unless is-so
    (error "it does not hold: ~A" what)))

(defun check-parts (text &rest parts)
  "Each part has to stand in the text."
  (dolist (part parts)
    (unless (contains part text)
      (error "~S does not stand in ~S" part (cut-text text +most-told+)))))

(defun check-each (function items &key (name #'first))
  "Calls the function with each item, also after one of them was wrong. Names each that was."
  (let ((problems (loop for item in items
                        for problem = (nth-value 1 (ignore-errors (funcall function item)))
                        when problem
                          collect (format nil "~A: ~A" (funcall name item) problem))))
    (when problems
      (error "~D of ~D are wrong:~{~%  ~A~}" (length problems) (length items) problems))))

(defun await (question &key (seconds 10))
  "Asks again and again. Gives the first answer that is no NIL, or NIL when the time is over."
  (loop with end = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        for answer = (funcall question)
        when answer
          return answer
        when (> (get-internal-real-time) end)
          return nil
        do (sleep 0.02)))

(defun read-field (value &rest steps)
  "The inner value at the end of the steps. It is a fault when none is there."
  (multiple-value-bind (found is-there) (apply #'find-json value steps)
    (unless is-there
      (error "there is no ~{~A~^ ~} in ~A" steps (describe-value value)))

    found))

(defun read-fields (values &rest steps)
  "The same inner value of each, as a list."
  (map 'list
       (lambda (value)
         (apply #'read-field value steps))
       values))

(defun make-point (line column)
  (make-json-object "line" line "column" column))

(defun make-place (file line column end-line end-column)
  "A place as the service writes it, which counts from 0."
  (make-json-object "file" file
                    "start" (make-point line column)
                    "end" (make-point end-line end-column)))
