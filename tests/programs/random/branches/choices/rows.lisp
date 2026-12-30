;;;; A when with two rows as text and as work, with numbers that are right in one row alone.

(defpackage :choices-rows
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :shared-choices)
  (:export #:make-row-maker #:draw-row-choice))

(in-package :choices-rows)

(defparameter *deepest-row* 2)

(defparameter *tests*
  '(make-pair-test make-pair-test make-pair-test make-mask-test make-number-test
    make-joined-test))

(defstruct row-maker
  source
  parameters)

;; Each of the numbers is a cons of a type and an expression.
(defstruct row-test
  condition
  (yes-numbers '())
  (no-numbers '()))

(defun make-exact-step (name sign amount)
  "The sum or difference does not wrap."
  (let ((change (if (string= sign "+") #'+ #'-)))
    (make-expression :text (format nil "~a ~a ~d" name sign amount)
                     :work (lambda (state) (funcall change (read-name state name) amount)))))

(defun make-difference (high low)
  (let ((high-name (value-name high))
        (low-name (value-name low)))
    (cons (value-type high)
          (make-expression :text (format nil "~a - ~a" high-name low-name)
                           :work (lambda (state)
                                   (- (read-name state high-name) (read-name state low-name)))))))

(defun make-comparison-test (source one two)
  (let* ((sign (choose source *ordering-signs*))
         (type (value-type one))
         (is-ordered (and (not (is-signed type)) (string/= sign "==")))
         (low (if (string= sign ">") two one))
         (high (if (string= sign ">") one two)))
    (make-row-test
     :condition (compare-expressions sign (read-value one) (read-value two))
     :yes-numbers (append (when is-ordered
                            (list (make-difference high low)))
                          (when (string= sign "<")
                            (list (cons type (make-exact-step (value-name one) "+" 1)))))
     :no-numbers (when is-ordered
                   (list (make-difference low high))))))

(defun is-partner (value one)
  "A partner is another value of the same type."
  (and (string= (value-type value) (value-type one))
       (string/= (value-name value) (value-name one))))

(defun make-pair-test (maker values)
  (let* ((source (row-maker-source maker))
         (one (choose source values))
         (partners (remove-if-not (lambda (value) (is-partner value one)) values)))
    (if (zerop (length partners))
        (make-number-test maker values)
        (make-comparison-test source one (choose source partners)))))

(defun make-mask-test (maker values)
  (let* ((source (row-maker-source maker))
         (name (value-name (choose source values)))
         (mask (choose-one-of source 1 2 4 6 64)))
    (make-row-test
     :condition (make-expression
                 :text (format nil "(~a & ~d) == 0" name mask)
                 :work (lambda (state) (zerop (logand (read-name state name) mask)))))))

(defun list-narrower-casts (one end)
  "These casts keep the value, as it is below the end."
  (let ((name (value-name one)))
    (loop for type in *type-names*
          unless (or (string= type (value-type one))
                     (> (1- end) (find-most type)))
            collect (cons type (make-expression
                                :text (format nil "(~a as ~a)" name type)
                                :work (lambda (state) (read-name state name)))))))

(defun make-value-shift (origin distance sign)
  (let ((name (value-name origin))
        (type (value-type origin))
        (amount (value-name distance)))
    (make-expression
     :text (format nil "(~a ~a ~a)" name sign amount)
     :work (if (string= sign "<<")
               (lambda (state)
                 (cut-number (ash (read-name state name) (read-name state amount)) type))
               (lambda (state)
                 (ash (read-name state name) (- (read-name state amount))))))))

(defun list-shifts (parameters distance end)
  "The distance is below the end, so a parameter at least that wide may shift by it."
  (loop for origin in parameters
        for type = (value-type origin)
        when (>= (find-width type) end)
          append (list (cons type (make-value-shift origin distance "<<"))
                       (cons type (make-value-shift origin distance ">>")))))

(defun list-below-numbers (maker one end)
  "The value has to be unsigned, and these are right only where it is below the end."
  (let* ((type (value-type one))
         (more (1+ (- (find-most type) end))))
    (append (list (cons type (make-exact-step (value-name one) "+" more)))
            (list-narrower-casts one end)
            (list-shifts (row-maker-parameters maker) one end))))

(defun make-below-condition (name end)
  (make-expression :text (format nil "~a < ~d" name end)
                   :work (lambda (state) (< (read-name state name) end))))

(defun make-number-test (maker values)
  (let* ((source (row-maker-source maker))
         (one (choose source values))
         (name (value-name one))
         (type (value-type one))
         (most (find-most type))
         (ends (remove-if (lambda (end) (> end most)) '(1 8 32 40 100 128)))
         (end (choose source ends)))
    (make-row-test
     :condition (make-below-condition name end)
     :yes-numbers (unless (is-signed type)
                    (list-below-numbers maker one end))
     :no-numbers (unless (is-signed type)
                   (list (cons type (make-exact-step name "-" end)))))))

(defun ends-with (text ending)
  (let ((start (- (length text) (length ending))))
    (and (>= start 0)
         (string= ending text :start2 start))))

(defun print-joined-conditions (word one two)
  (format nil "(~a) ~a (~a)"
          (expression-text (row-test-condition one))
          word
          (expression-text (row-test-condition two))))

(defun make-and-test (one two)
  (make-row-test
   :condition (make-expression
               :text (print-joined-conditions "and" one two)
               :work (lambda (state)
                       (and (work-out (row-test-condition one) state)
                            (work-out (row-test-condition two) state))))
   :yes-numbers (row-test-yes-numbers one)))

(defun make-or-test (one two)
  (make-row-test
   :condition (make-expression
               :text (print-joined-conditions "or" one two)
               :work (lambda (state)
                       (or (work-out (row-test-condition one) state)
                           (work-out (row-test-condition two) state))))
   :no-numbers (row-test-no-numbers one)))

(defun make-joined-test (maker values)
  "Joined tests let one of the rows be reached by two ways."
  (let ((one (make-pair-test maker values))
        (two (make-mask-test maker values)))
    ;; The build forgets what a test below 1 says when a second test reads the same value.
    (loop while (ends-with (expression-text (row-test-condition one)) " < 1")
          do (setf one (make-pair-test maker values)))

    (if (is-chosen (row-maker-source maker) 0.5d0)
        (make-and-test one two)
        (make-or-test one two))))

(defun draw-test (maker values)
  (funcall (choose (row-maker-source maker) *tests*) maker values))

(defun pick-expression (source type values)
  "It casts a value when none has the type."
  (let ((fitting (remove-if-not (lambda (value) (string= (value-type value) type)) values)))
    (if (plusp (length fitting))
        (read-value (choose source fitting))
        (draw-cast source (choose source values) type))))

(defun make-shift-step (source type expression)
  (let ((distance (draw-range source 1 (find-width type))))
    (make-expression
     :text (format nil "(((~a) as ~a) >> ~d)" (expression-text expression) type distance)
     :work (lambda (state) (ash (work-out expression state) (- distance))))))

(defun make-operator-step (source type expression)
  (let ((sign (choose-one-of source "+%" "-%" "^" "&" "|"))
        (more (choose-one-of source 1 3 15 85 127)))
    (make-expression
     :text (format nil "(((~a) as ~a) ~a ~d)" (expression-text expression) type sign more)
     :work (lambda (state)
             (cut-number (apply-operator sign (work-out expression state) more) type)))))

(defun add-more-steps (source type expression)
  "Adds none, one or two steps, which all wrap."
  (loop repeat (choose-one-of source 0 0 1 1 2)
        do (setf expression (if (is-chosen source 0.25d0)
                                (make-shift-step source type expression)
                                (make-operator-step source type expression))))

  expression)

(defun draw-side (source type values numbers)
  "A row gives a number that is right there alone, a value or a short sum."
  (let ((fitting (loop for (given . expression) in numbers
                       when (string= given type)
                         collect expression)))
    (cond ((and fitting (is-chosen source 0.6d0))
           (add-more-steps source type (choose source fitting)))
          ((is-chosen source 0.25d0)
           (pick-expression source type values))
          (t
           (add-more-steps source type (pick-expression source type values))))))

(defun draw-row (maker type values numbers depth)
  (let ((source (row-maker-source maker)))
    (if (and (< depth *deepest-row*) (is-chosen source 0.15d0))
        (draw-row-choice maker type values (1+ depth))
        (draw-side source type values numbers))))

(defun draw-row-choice (maker type values depth)
  "The when has two rows, and a row may hold another when."
  (let* ((test (draw-test maker values))
         (condition (row-test-condition test))
         (yes (draw-row maker type values (row-test-yes-numbers test) depth))
         (no (draw-row maker type values (row-test-no-numbers test) depth)))
    (make-expression
     :text (print-when (expression-text condition) (expression-text yes) (expression-text no))
     :work (lambda (state) (work-out (if (work-out condition state) yes no) state)))))
