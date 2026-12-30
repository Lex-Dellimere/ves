;;;; What a call of a random function does: its values by name, its checks and how it ends.

(defpackage :out-of-range-model
  (:use :cl :word-model)
  (:import-from :steps #:make-statement #:statement-work)
  (:export #:*types* #:find-type-low #:find-type-high #:is-in-type #:wrap-to #:clamp-to
           #:cut-word #:cut-quotient #:find-rest
           #:line #:make-line #:line-text #:line-span #:line-is-taken-out #:line-is-passed
           #:make-environment #:read-variable #:write-variable #:change-variable #:change-sum
           #:add-to-sum #:fail-check #:leave-function #:make-checked-statement
           #:random-function #:make-random-function #:random-function-lines
           #:random-function-calls #:run-call))

(in-package :out-of-range-model)

;; The order counts, since the types of the variables are drawn from it.
(defparameter *types*
  '(("u8" 0 255) ("u16" 0 65535) ("u32" 0 #xFFFFFFFF) ("i32" #x-80000000 #x7FFFFFFF)
    ("i16" -32768 32767) ("i8" -128 127) ("Level" 3 200) ("Near" -50 50) ("Place" 0 7)))

(defun find-type-low (type)
  (second (assoc type *types* :test #'string=)))

(defun find-type-high (type)
  (third (assoc type *types* :test #'string=)))

(defun is-in-type (number type)
  (<= (find-type-low type) number (find-type-high type)))

(defun wrap-to (number type)
  (let ((low (find-type-low type)))
    (+ low (mod (- number low) (1+ (- (find-type-high type) low))))))

(defun clamp-to (number type)
  (max (find-type-low type) (min (find-type-high type) number)))

(defun cut-word (number)
  (cut-number number "u32"))

(defun cut-quotient (one two)
  "The quotient that is cut toward zero."
  (values (truncate one two)))

(defun find-rest (one two)
  (- one (* two (cut-quotient one two))))

(defstruct line
  "A line of a function. A check starts on it, or it is plain text. The span counts the lines that
go with it when it is taken out."
  text
  (span 1)
  is-taken-out
  is-passed)

;; A list is a Lisp list and a Maybe without a value is :nothing.
(defstruct environment
  "The values that a call of a function holds by their names."
  (values (make-hash-table :test #'equal)))

(defun read-variable (environment name)
  "The value of a name. The length of a list is worked out unless it is stored."
  (multiple-value-bind (value is-there) (gethash name (environment-values environment))
    (if is-there
        value
        (length (read-variable environment (subseq name (length "length(") (1- (length name))))))))

(defun write-variable (environment name value)
  (setf (gethash name (environment-values environment)) value))

(defun change-variable (environment name change)
  (write-variable environment name (funcall change (read-variable environment name))))

(defun change-sum (environment change)
  "Puts what the function makes of the sum into it, cut to a word."
  (change-variable environment "sum" (lambda (sum) (cut-word (funcall change sum)))))

(defun add-to-sum (environment number)
  (change-sum environment (lambda (sum) (+ sum number))))

(defun leave-function ()
  (throw 'stopped :left))

(defun fail-check (line code)
  "Ends the call with a fault at the line, which is :promise for the check of a promise."
  (throw 'stopped (list :fault line code)))

(defun make-checked-statement (lines work)
  "A statement with one check, which starts on its first line. Taken out, it adds 1 to the sum."
  (let ((first-line (first lines)))
    (setf (line-span first-line) (length lines))

    (make-statement
     :lines lines
     :work (lambda (environment)
             (if (line-is-taken-out first-line)
                 (add-to-sum environment 1)
                 (progn
                   (funcall work environment)
                   (setf (line-is-passed first-line) t)))))))

(defstruct random-function
  "The first values are pairs of a name and a function of the number of a call. A call is a list
of a number and the items of a list."
  lines
  body
  first-values
  is-growing
  calls)

(defun make-call-environment (function number items)
  (let ((environment (make-environment)))
    (loop for (name value) in (list (list "n" number) (list "sum" number)
                                    (list "la" '()) (list "lb" '(4 5))
                                    (list "ev" 4) (list "sp.low" 3) (list "sp.high" 1000)
                                    (list "table" '(3 1 4 1 5 9 2 6)) (list "list" '(1 2 3 4))
                                    (list "some" items) (list "length(some)" (length items)))
          do (write-variable environment name value))

    (loop for (name . first-value) in (random-function-first-values function)
          do (write-variable environment name (funcall first-value number)))

    environment))

(defun fold-lists (function environment)
  "The items of the lists count in the sum of a call that reaches the end."
  (dolist (name (if (random-function-is-growing function) '("list" "la" "lb") '("list")))
    (dolist (item (read-variable environment name))
      (change-sum environment (lambda (sum) (+ (* sum 31) item))))))

(defun run-call (function number items)
  "Gives (:value sum), or (:fault line code) with a line of the function or :promise."
  (let* ((environment (make-call-environment function number items))
         (ending (catch 'stopped
                   (funcall (statement-work (random-function-body function)) environment)
                   (fold-lists function environment)
                   :left)))
    (if (eq ending :left)
        (list :value (read-variable environment "sum"))
        ending)))
