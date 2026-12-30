;;;; Reads a rule over two bytes, word by word, and works it out with the precedence of Python.

(defpackage :same-rules-reader
  (:use :cl :word-model)
  (:export #:read-rule #:may-hold #:find-broken-pair))

(in-package :same-rules-reader)

(defparameter *operators*
  (list (cons "%" #'mod)
        (cons "&" #'logand)
        (cons ">>" (lambda (number distance) (ash number (- distance))))))

(defun is-next (words word)
  (and words (string= (first words) word)))

(defun make-byte-reader (name)
  (cond
    ((string= name "one") (lambda (one two) (declare (ignore two)) one))
    ((string= name "two") (lambda (one two) (declare (ignore one)) two))
    (t (error "no byte has the name ~a" name))))

(defun read-operation (words)
  "A name in parentheses with one operator and a number. Gives its work and the words behind it."
  (destructuring-bind (name sign number closing &rest left-words) (rest words)
    (declare (ignore closing))

    (let ((read-operand (make-byte-reader name))
          (operate (cdr (assoc sign *operators* :test #'string=)))
          (other (parse-integer number)))
      (values (lambda (one two) (funcall operate (funcall read-operand one two) other))
              left-words))))

(defun read-term (words)
  (if (is-next words "(")
      (read-operation words)
      (values (make-byte-reader (first words)) (rest words))))

(defun read-comparison (words)
  (multiple-value-bind (work-term left-words) (read-term words)
    (destructuring-bind (sign number &rest after) left-words
      (let ((limit (parse-integer number)))
        (values (lambda (one two) (compare-numbers sign (funcall work-term one two) limit))
                after)))))

(defun opens-group (words)
  "Whether a parenthesis holds a rule. One that holds a term has an operator as its third word."
  (and (is-next words "(")
       (not (assoc (third words) *operators* :test #'string=))))

;; A group holds a rule, which may hold groups.
(declaim (ftype function read-either))

(defun read-group (words)
  (if (opens-group words)
      (multiple-value-bind (test left-words) (read-either (rest words))
        (values test (rest left-words)))
      (read-comparison words)))

(defun read-denial (words)
  (if (is-next words "not")
      (multiple-value-bind (test left-words) (read-denial (rest words))
        (values (lambda (one two) (not (funcall test one two)))
                left-words))
      (read-group words)))

(defun read-joined (words word read-part join-tests)
  "Parts with the word between them, joined from the left."
  (multiple-value-bind (test left-words) (funcall read-part words)
    (loop while (is-next left-words word)
          do (multiple-value-bind (next-test after) (funcall read-part (rest left-words))
               (setf test (funcall join-tests test next-test))
               (setf left-words after)))

    (values test left-words)))

(defun join-by-and (first-test second-test)
  (lambda (one two)
    (and (funcall first-test one two) (funcall second-test one two))))

(defun join-by-or (first-test second-test)
  (lambda (one two)
    (or (funcall first-test one two) (funcall second-test one two))))

(defun read-both (words)
  (read-joined words "and" #'read-denial #'join-by-and))

(defun read-either (words)
  (read-joined words "or" #'read-both #'join-by-or))

(defun read-rule (words)
  "A function of two bytes that says whether the pair keeps the rule."
  (multiple-value-bind (test left-words) (read-either words)
    (when left-words
      (error "a rule ends before ~{~a~^ ~}" left-words))

    test))

(defun may-hold (test)
  "Whether some pair of bytes keeps the rule."
  (loop for one below 256
          thereis (loop for two below 256
                          thereis (funcall test one two))))

(defun find-broken-pair (wanted-test given-test)
  "The first pair that keeps the given rule and breaks the wanted one, or nothing."
  (loop for one below 256
        do (loop for two below 256
                 when (and (funcall given-test one two)
                           (not (funcall wanted-test one two)))
                   do (return-from find-broken-pair (list one two)))))
