;;;; The words of the command line and the variables of the environment.

(defpackage :ves-base/options
  (:use :cl :ves-base/texts)
  (:export #:read-options #:describe-options #:environment-text #:command-line-fault #:fail-words))

(in-package :ves-base/options)

(define-condition command-line-fault (error)
  ((message :initarg :message :reader read-message))
  (:report (lambda (fault stream)
             (write-string (read-message fault) stream))))

(defun fail-words (control &rest arguments)
  (error 'command-line-fault :message (apply #'format nil control arguments)))

(defun environment-text (name &optional default)
  "The text of the variable, or the default if it is missing or empty."
  (let ((text (sb-ext:posix-getenv name)))
    (if (or (null text) (string= text ""))
        default
        text)))

(defun option-name (row)
  "The name with its two hyphens."
  (first (split-words (first row))))

(defun option-key (row)
  (intern (string-upcase (subseq (option-name row) 2)) :keyword))

(defun option-kind (row)
  (second row))

(defun parse-number (text)
  "A whole number, or a decimal one such as 0.4 as an exact fraction."
  (let* ((is-negative (starts-with "-" text))
         (digits (if is-negative (subseq text 1) text))
         (point (or (position #\. digits) (length digits)))
         (places (remove #\. digits :count 1)))
    (when (and (string/= places "") (every #'digit-char-p places))
      (let ((size (expt 10 (max 0 (- (length digits) point 1)))))
        (* (if is-negative -1 1) (/ (parse-integer places) size))))))

(defun parse-whole (text)
  (and (not (find #\. text)) (parse-number text)))

(defun convert-word (row word)
  "The value that the word stands for in an option of this kind."
  (flet ((demand (value description)
           (or value (fail-words "~A takes ~A, and got ~S" (option-name row) description word))))
    (case (option-kind row)
      ((:text :texts) word)
      (:whole (demand (parse-whole word) "a whole number"))
      (:number (demand (parse-number word) "a number"))
      (otherwise (demand (find word (option-kind row) :test #'string=)
                         (format nil "one of ~{~A~^, ~}" (option-kind row)))))))

(defun find-row (rows name)
  (or (find name rows :key #'option-name :test #'string=)
      (fail-words "there is no option ~A" name)))

(defun put-value (values row value)
  "The property list with the value. The kind :texts gathers all that come."
  (let* ((key (option-key row))
         (former (getf values key))
         (stored (if (eq (option-kind row) :texts)
                     (append former (list value))
                     value)))
    (setf (getf values key) stored)

    values))

(defun list-defaults (rows)
  (loop for row in rows
        append (list (option-key row) (third row))))

(defun split-assignment (word)
  "The name and the value of --name=value, or the word alone."
  (let ((place (and (starts-with "--" word) (position #\= word))))
    (if place
        (list (subseq word 0 place) (subseq word (1+ place)))
        (list word))))

(defun read-value (row words)
  "The value of the option, and the words after it."
  (cond ((eq (option-kind row) :flag) (values t words))
        (words (values (convert-word row (first words)) (rest words)))
        (t (fail-words "~A needs a value" (option-name row)))))

(defun read-options (rows words)
  "A property list with a value for each row, and a list of the plain words.
A row is an option with the name of its value, the kind, the default and the help, such as
(\"--count N\" :whole 100 \"how many programs\"). The kinds are :whole, :number, :text, :flag,
:texts for one that may come several times, and a list of the texts to choose from.
After -- all words are plain."
  (let ((values (list-defaults rows))
        (plain-words nil))
    (loop while words
          do (destructuring-bind (word . assigned) (split-assignment (pop words))
               (cond ((string= word "--")
                      (setf plain-words (revappend words plain-words))
                      (setf words nil))
                     ((starts-with "--" word)
                      (let ((row (find-row rows word)))
                        (multiple-value-bind (value rest) (read-value row (append assigned words))
                          (setf values (put-value values row value))
                          (setf words rest))))
                     (t
                      (push word plain-words)))))

    (values values (reverse plain-words))))

(defun describe-options (rows)
  "A line for each option, with its default."
  (let ((width (reduce #'max rows :key (lambda (row) (length (first row))) :initial-value 6)))
    (format nil "~:{  ~VA  ~A~@[ (~A)~]~%~}  ~VA  prints this~%"
            (loop for (name kind default help) in rows
                  collect (list width name help (and (not (eq kind :flag)) default)))
            width
            "--help")))
