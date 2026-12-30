;;;; Reads the words behind a command.

(defpackage :options
  (:use :cl)
  (:export #:usage-error #:refuse #:read-options #:find-option #:find-options #:read-integer
           #:read-decimal #:read-number))

(in-package :options)

(define-condition usage-error (error)
  ((text :initarg :text :reader usage-text))
  (:report (lambda (condition stream)
             (write-string (usage-text condition) stream))))

(defun refuse (control &rest arguments)
  (error 'usage-error :text (apply #'format nil control arguments)))

;;; Numbers

(defun read-integer (text)
  (or (ignore-errors (parse-integer text))
      (refuse "~A is no whole number" text)))

(defun read-decimal (text)
  "The exact number that a text such as 12.5 writes."
  (let* ((point (or (position #\. text) (length text)))
         (digits (remove #\. text :count 1))
         (places (max 0 (- (length text) point 1))))
    (/ (or (ignore-errors (parse-integer digits))
           (refuse "~A is no number" text))
       (expt 10 places))))

(defun read-number (text)
  (coerce (read-decimal text) 'double-float))

;;; Options. A table lists them as (name . read), where read makes a value from the word behind the
;;; option, and is NIL for an option that stands alone.

(defun is-option (word)
  (and (> (length word) 2)
       (string= "--" word :end2 2)))

(defun read-options (words table)
  "The options as a list of (name . value) in their order, and the other words."
  (loop with options = '()
        with others = '()
        while words
        do (let* ((word (pop words))
                  (entry (assoc word table :test #'string=)))
             (cond ((not (is-option word)) (push word others))
                   ((null entry) (refuse "there is no option ~A" word))
                   ((null (cdr entry)) (push (cons word t) options))
                   ((null words) (refuse "~A needs a value" word))
                   (t (push (cons word (funcall (cdr entry) (pop words))) options))))
        finally (return (values (nreverse options) (nreverse others)))))

(defun find-options (options name)
  "Every value that an option was given."
  (loop for (key . value) in options
        when (string= key name)
          collect value))

(defun find-option (options name &optional default)
  "The last value that an option was given."
  (let ((values (find-options options name)))
    (if values
        (first (last values))
        default)))
