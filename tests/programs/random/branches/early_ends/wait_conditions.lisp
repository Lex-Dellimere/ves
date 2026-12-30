;;;; Conditions of a wait: tests that change nothing, and calls that change a variable at each look.

(defpackage :early-ends-wait-conditions
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :early-ends-tests)
  (:export #:condition-of-wait #:condition-of-wait-text #:condition-of-wait-cycles
           #:condition-of-wait-look #:draw-wait-condition #:list-wait-helpers))

(in-package :early-ends-wait-conditions)

(defparameter *short-cycles* '(1 20 100 400))

(defparameter *long-cycles* 2000000000
  "A condition that comes true in the end does so long before.")

(defstruct condition-of-wait
  "The look gets the state, does what all looks together do, and says whether the condition held."
  text
  cycles
  look)

(defparameter *helper-types* '("u8" "u16" "u32" "u64" "i32"))

(defun print-raising (type)
  "Each look adds 1, and the last of eight looks at most holds."
  (format nil "raise_~a(change number: ~a) = bool {
    number = number +% 1
    (number & 7) == 3
}

"
          type type))

(defun print-marking (type)
  "The first look sets two bits, and no look holds."
  (format nil "mark_~a(change number: ~a) = bool {
    number = number | 5
    false
}

"
          type type))

(defun list-wait-helpers (text)
  "The functions that the text calls."
  (loop for type in *helper-types*
        append (loop for (word print) in '(("raise" print-raising) ("mark" print-marking))
                     when (search (format nil "~a_~a(" word type) text)
                       collect (funcall print type))))

(defun raise-until-held (state name type)
  (loop until (raise-once state name type))

  t)

(defun draw-raising (writer)
  (let* ((variable (choose (writer-source writer) (writer-variables writer)))
         (name (value-name variable))
         (type (value-type variable)))
    (make-condition-of-wait :text (format nil "raise_~a(~a)" type name)
                            :cycles *long-cycles*
                            :look (lambda (state) (raise-until-held state name type)))))

(defun draw-marking (writer)
  (let* ((source (writer-source writer))
         (variable (choose source (writer-variables writer)))
         (name (value-name variable))
         (type (value-type variable)))
    (make-condition-of-wait :text (format nil "mark_~a(~a)" type name)
                            :cycles (choose source *short-cycles*)
                            :look (lambda (state)
                                    (setf (gethash name state)
                                          (cut-number (logior (read-name state name) 5) type))
                                    nil))))

(defun draw-still (writer)
  "A test of names that nothing changes while the wait looks. A function that somebody handed in may
change one, and nobody knows how often a wait looks."
  (let* ((source (writer-source writer))
         (inner (copy-writer writer)))
    (setf (writer-keepers inner) '())
    (setf (writer-functions inner) '())

    (let ((test (draw-test inner 1)))
      (make-condition-of-wait :text (expression-text test)
                              :cycles (choose source *short-cycles*)
                              :look (lambda (state) (work-out test state))))))

(defun draw-never (writer)
  (let ((source (writer-source writer)))
    (make-condition-of-wait :text (choose-one-of source "false" "Atomic::read(zero) == 9")
                            :cycles (choose source *short-cycles*)
                            :look (constantly nil))))

(defun draw-wait-condition (writer)
  (ecase (draw-below (writer-source writer) 4)
    (0 (draw-raising writer))
    (1 (draw-marking writer))
    (2 (draw-still writer))
    (3 (draw-never writer))))
