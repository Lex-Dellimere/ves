;;;; Random numbers and tests of lambdas.lisp, made of the names that a place can read.

(defpackage :lambdas-numbers
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps :lambdas-helpers)
  (:import-from :shared-choices #:compare-expressions)
  (:export #:read-given #:draw-number #:draw-changing #:draw-test))

(in-package :lambdas-numbers)

(defparameter *parts* '(1 2 3 5 7 16 31 255 1000))

(defparameter *change-share* 0.35d0)

(defparameter *comparison-signs* '("<" "<=" ">" ">=" "==" "!="))

(defun read-given (name)
  (read-value (make-value :name name)))

(defun combine-words (sign one two)
  (make-expression :text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two))
                   :work (lambda (given)
                           (calculate sign (work-out one given) (work-out two given) "u32"))))

(defun divide-word (expression sign part operation)
  (make-expression :text (format nil "((~a ~a ~d) as u32)" (expression-text expression) sign part)
                   :work (lambda (given)
                           (values (funcall operation (work-out expression given) part)))))

(defun call-on-two (control one two operation)
  "The control string of format takes the texts of both, and the operation takes their numbers."
  (make-expression :text (format nil control (expression-text one) (expression-text two))
                   :work (lambda (given)
                           (funcall operation (work-out one given) (work-out two given)))))

(defun read-field (field)
  (make-expression :text (format nil "state.~a" field)
                   :work (lambda (given)
                           (gethash field (gethash "state" given)))))

(defun read-list-item (place)
  (make-expression :text (format nil "state.list[~d]" place)
                   :work (lambda (given)
                           (aref (gethash "list" (gethash "state" given)) place))))

(defun draw-field (source)
  "A part of the record that the lambdas change."
  (let ((place (draw-below source 4)))
    (choose source (list (read-field "n") (read-field "m") (read-list-item place)))))

(defun draw-simple (source one two)
  (let ((part (choose source *parts*)))
    (choose source
            (list (combine-words "|" one (make-fixed part))
                  (combine-words "&" one (make-fixed part))
                  (combine-words "*%" one (make-fixed part))
                  (divide-word one "/" part #'floor)
                  (divide-word one "%" part #'mod)
                  (combine-words "+%" one two)
                  (combine-words "^" one two)))))

(defun find-pair-first (number other)
  (values (make-pair number other)))

(defun find-pair-second (number other)
  (nth-value 1 (make-pair number other)))

(defun draw-called (source one two)
  (choose source
          (list (call-on-two "max([~a, ~a])" one two #'max)
                (call-on-two "thirds(~a, ~a)" one two #'count-thirds)
                (call-on-two "pair_of(~a, ~a).a" one two #'find-pair-first)
                (call-on-two "(pair_of(~a, ~a).b as u32)" one two #'find-pair-second))))

(defun draw-joined (source names depth)
  (let* ((one (draw-number source names (1+ depth)))
         (two (draw-number source names (1+ depth)))
         (maker (choose-one-of source #'draw-simple #'draw-simple #'draw-called)))
    (funcall maker source one two)))

(defun draw-number (source names &optional (depth 0))
  (cond
    ((is-chosen source 0.18d0) (draw-field source))
    ((or (is-chosen source 0.28d0) (> depth 2)) (read-given (choose source names)))
    (t (draw-joined source names depth))))

(defun make-bump (field by)
  (make-expression :text (format nil "bumped(state.~a, ~a)" field (expression-text by))
                   :work (lambda (given)
                           (bump-field (gethash "state" given) field (work-out by given)))))

(defun make-move (by)
  (make-expression :text (format nil "moved(state, ~a)" (expression-text by))
                   :work (lambda (given)
                           (move-items (gethash "state" given) (work-out by given)))))

(defun add-words (one two)
  (calculate "+%" one two "u32"))

(defun draw-change-beside (source names number)
  (let* ((by (draw-number source names 2))
         (change (choose source (list (make-bump "n" by) (make-bump "m" by) (make-move by)))))
    (if (is-chosen source 0.5d0)
        (call-on-two "((~a) +% ~a)" number change #'add-words)
        (call-on-two "(~a ^ (~a))" change number #'logxor))))

(defun draw-changing (source names)
  "The body of a lambda, which may change the record before or after it reads it."
  (let ((number (draw-number source names)))
    (if (> (draw-fraction source) *change-share*)
        number
        (draw-change-beside source names number))))

(defun draw-test (source names)
  (let* ((one (draw-changing source names))
         (two (draw-number source names 2))
         (sign (choose source *comparison-signs*)))
    (compare-expressions sign one two)))
