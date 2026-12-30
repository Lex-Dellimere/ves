;;;; Random numbers and tests, with calls of functions that take functions behind and, or and not.

(defpackage :early-ends-tests
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :early-ends-keepers)
  (:export #:writer #:make-writer #:copy-writer #:writer-source #:writer-values #:writer-variables
           #:writer-functions #:writer-keepers #:writer-result #:writer-counter #:writer-has-waits
           #:make-counter #:take-new-name
           #:draw-number #:draw-test #:make-cast #:make-fixed #:mix-numbers
           #:*test-function* #:*number-function* #:raise-once))

(in-package :early-ends-tests)

(defparameter *test-function* "(u32) -> bool")

(defparameter *number-function* "(u32) -> u32")

(defparameter *signs* '("+%" "-%" "*%" "^" "&" "|"))

(defparameter *comparison-signs* '("<" ">" "==" "!=" "<=" ">="))

(defstruct counter
  (count 0))

(defstruct writer
  "What the place in the program may use. A result is bool or the type of a number."
  source
  values
  variables
  functions
  keepers
  result
  counter
  has-waits)

(defun take-new-name (writer word)
  (format nil "~a~d" word (incf (counter-count (writer-counter writer)))))

(defun make-fixed (number)
  (make-expression :text (format nil "~d" number) :work (constantly number)))

(defun make-cast (expression given wanted)
  (if (string= given wanted)
      expression
      (make-expression :text (format nil "wrap(~a, ~a)" (expression-text expression) wanted)
                       :work (lambda (state) (cut-number (work-out expression state) wanted)))))

(defun list-numbers (writer)
  "The names in reach that hold numbers."
  (remove "bool" (append (writer-values writer) (writer-variables writer))
          :key #'value-type
          :test #'string=))

(defun list-truths (writer)
  (remove "bool" (writer-values writer) :key #'value-type :test-not #'string=))

(defun draw-name (writer)
  "A name that holds a number, as a u32."
  (let ((value (choose (writer-source writer) (list-numbers writer))))
    (make-cast (read-value value) (value-type value) "u32")))

(defun mix-numbers (sign one two)
  (make-expression :text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (cut-number (apply-operator sign
                                                       (work-out one state)
                                                       (work-out two state))
                                       "u32"))))

(defun draw-fixed (source)
  (make-fixed (choose-one-of source 1 2 3 5 7 11 31 100 255 65535)))

(defun find-functions (writer type)
  (remove type (writer-functions writer) :key #'value-type :test-not #'string=))

(defun call-function (function given)
  "A call of a parameter that is a function."
  (let ((name (value-name function)))
    (make-expression :text (format nil "~a(~a)" name (expression-text given))
                     :work (lambda (state)
                             (funcall (read-name state name) (work-out given state))))))

(defun draw-number (writer &optional (depth 1))
  "A u32 that no call changes on its way."
  (let* ((source (writer-source writer))
         (functions (find-functions writer *number-function*))
         (name (draw-name writer)))
    (cond
      ((or (zerop depth) (is-chosen source 0.3d0)) name)
      ((and functions (is-chosen source 0.3d0))
       (call-function (choose source functions) (draw-number writer 0)))
      (t (mix-numbers (choose source *signs*)
                      name
                      (if (is-chosen source 0.6d0)
                          (draw-fixed source)
                          (draw-number writer (1- depth))))))))

(defun compare-numbers-of (sign one two)
  (make-expression :text (format nil "~a ~a ~a" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (compare-numbers sign (work-out one state) (work-out two state)))))

(defun draw-comparison (writer)
  "A test of a few bits, or of a whole number."
  (let ((source (writer-source writer)))
    (if (is-chosen source 0.6d0)
        (let ((mask (choose-one-of source 1 2 3 7)))
          (compare-numbers-of (choose-one-of source "==" "!=")
                              (mix-numbers "&" (draw-number writer) (make-fixed mask))
                              (make-fixed (if (= mask 2) 2 (draw-below source (1+ mask))))))
        (compare-numbers-of (choose source *comparison-signs*)
                            (draw-number writer)
                            (draw-fixed source)))))

(defun find-list-name (variable)
  "The list of an item such as list3[1], or the whole name of another variable."
  (let ((name (value-name variable)))
    (subseq name 0 (position #\[ name))))

(defun hide-changed (writer changed)
  "What is left to read while a call changes these names. A list counts as a whole."
  (let ((inner (copy-writer writer))
        (names (mapcar #'find-list-name changed)))
    (setf (writer-variables inner)
          (remove-if (lambda (variable)
                       (member (find-list-name variable) names :test #'string=))
                     (writer-variables writer)))

    inner))

(defun raise-once (state name type)
  "What raise_u32 and its like do in one call."
  (let ((number (cut-number (1+ (read-name state name)) type)))
    (setf (gethash name state) number)
    (= (logand number 7) 3)))

(defun draw-changing-test (writer)
  "A test that adds 1 to a variable each time that somebody asks."
  (let* ((variable (choose (writer-source writer) (writer-variables writer)))
         (name (value-name variable))
         (type (value-type variable)))
    (make-expression :text (format nil "raise_~a(~a)" type name)
                     :work (lambda (state) (raise-once state name type)))))

(defun draw-body-test (writer)
  "The test of a function without a name. Some change a variable of the function around them."
  (let ((source (writer-source writer)))
    (if (and (writer-variables writer) (is-chosen source 0.3d0))
        (join-tests (choose-one-of source "and" "or")
                    (draw-changing-test writer)
                    (draw-test (hide-all-variables writer) 0))
        (draw-test writer 1))))

(defun hide-all-variables (writer)
  (let ((inner (copy-writer writer)))
    (setf (writer-variables inner) '())

    inner))

(defun draw-function (writer type)
  "The text of a function without a name, and what makes it from the state of its writer."
  (let* ((name (take-new-name writer "seen"))
         (inner (copy-writer writer)))
    (setf (writer-values inner) (cons (make-value :name name :type "u32") (writer-values writer)))
    (setf (writer-keepers inner) '())

    (let ((body (if (string= type *test-function*)
                    (draw-body-test inner)
                    (draw-number inner))))
      (values (format nil "(~a) -> ~a" name (expression-text body))
              (lambda (state)
                (lambda (number)
                  (setf (gethash name state) number)
                  (work-out body state)))))))

(defun match-variables (source keeper variables)
  "One variable for each change parameter, or NIL when there are too few of a type."
  (let ((left (shuffle source variables))
        (chosen '()))
    (dolist (change (keeper-changes keeper) (reverse chosen))
      (let ((fitting (find (value-type change) left :key #'value-type :test #'string=)))
        (unless fitting
          (return nil))

        (setf left (remove fitting left))
        (push fitting chosen)))))

(defun print-call (keeper changed items function-texts)
  (format nil "~a(~{~a~^, ~})"
          (keeper-name keeper)
          (append (mapcar #'value-name changed) (mapcar #'expression-text items) function-texts)))

(defun write-call (writer keeper changed)
  (let* ((inner (hide-changed writer changed))
         (items (loop repeat (length (keeper-items keeper))
                      collect (draw-number inner)))
         (functions (loop for parameter in (keeper-functions keeper)
                          collect (multiple-value-list
                                   (draw-function inner (value-type parameter))))))
    (make-expression :text (print-call keeper changed items (mapcar #'first functions))
                     :work (make-keeper-call keeper
                                             (mapcar #'value-name changed)
                                             items
                                             (mapcar #'second functions)))))

(defun draw-call (writer)
  "A call that gives a truth value, or NIL when no function fits."
  (let* ((source (writer-source writer))
         (keepers (writer-keepers writer))
         (keeper (when keepers
                   (choose source keepers)))
         (changed (when keeper
                    (match-variables source keeper (writer-variables writer)))))
    (when changed
      (let ((call (write-call writer keeper changed)))
        (if (string= (keeper-result keeper) "bool")
            call
            (compare-numbers-of (choose source *comparison-signs*) call (draw-fixed source)))))))

(defun join-tests (word one two)
  (make-expression :text (format nil "(~a) ~a (~a)"
                                 (expression-text one) word (expression-text two))
                   :work (if (string= word "and")
                             (lambda (state) (and (work-out one state) (work-out two state)))
                             (lambda (state) (or (work-out one state) (work-out two state))))))

(defun turn-test (test)
  (make-expression :text (format nil "not (~a)" (expression-text test))
                   :work (lambda (state) (not (work-out test state)))))

(defun draw-plain-test (writer)
  "A test of one part that calls no function of the program."
  (let* ((source (writer-source writer))
         (functions (find-functions writer *test-function*))
         (truths (list-truths writer)))
    (cond
      ((and functions (is-chosen source 0.4d0))
       (call-function (choose source functions) (draw-number writer)))
      ((and truths (is-chosen source 0.3d0)) (read-value (choose source truths)))
      (t (draw-comparison writer)))))

(defun draw-single-test (writer)
  (or (when (is-chosen (writer-source writer) 0.55d0)
        (draw-call writer))
      (draw-plain-test writer)))

(defun draw-test (writer &optional (depth 2))
  (let ((source (writer-source writer)))
    (cond
      ((or (zerop depth) (is-chosen source 0.4d0)) (draw-single-test writer))
      ((is-chosen source 0.15d0) (turn-test (draw-test writer (1- depth))))
      (t (let* ((one (draw-test writer (1- depth)))
                (two (draw-test writer (1- depth))))
           (join-tests (choose-one-of source "and" "or") one two))))))
