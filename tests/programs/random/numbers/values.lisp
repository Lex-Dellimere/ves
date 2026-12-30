;;;; Pure functions that the compiler works out itself, against exact numbers.

;; ONLY=numbers or ONLY=parts takes one side alone, else even seeds take numbers and odd ones parts.
;; LEVEL sets the proof level, and TARGET the target, which also sets the width of usize.

(defpackage :values
  (:use :cl :ves-base/seeded-random :numbers-model :routines :numbers-made :values-draft
        :values-uses)
  (:import-from :ves-base/options #:environment-text)
  (:import-from :ves-base/texts #:cut-text)
  (:import-from :values-ends #:write-named-ends)
  (:export #:write-program #:*write-parts*))

(in-package :values)

(defparameter *levels* '("Flow" "Errors" "Contracts"))

(defparameter *write-parts* nil
  "Gives the head and the functions on lists and records for a seed and a draft, once the part
that ports them is loaded.")

(defstruct worked
  "The head of the source, its level and the draft with all lines."
  head
  level
  draft)

(defun write-samples (maker source made)
  (loop repeat (draw-inclusive source 2 5)
        collect (let ((arguments (loop for kind in (made-function-takes made)
                                       collect (sample-value maker kind))))
                  (make-example :arguments arguments
                                :value (funcall (made-function-work made) arguments)))))

(defun write-numbered-function (maker source index)
  "A function and the samples of it, as a pair."
  (let ((made (write-function maker (format nil "worked_~d" index))))
    (cons (make-known :name (made-function-name made)
                      :takes (made-function-takes made)
                      :gives (made-function-gives made)
                      :text (made-function-text made))
          (write-samples maker source made))))

(defun write-number-functions (seed draft)
  "Functions on numbers of every kind, and the head of the source."
  (let* ((source (make-chance seed))
         (maker (make-program-maker source)))
    (declare-rules maker)
    (declare-records maker)
    (declare-choices maker)
    (declare-changers maker)

    (let ((functions (loop for index below (draw-inclusive source 1 4)
                           collect (write-numbered-function maker source index))))
      (write-named-ends draft maker source)

      (values (format nil "~a~%" (maker-head-text maker)) functions))))

(defun is-numbers-seed (seed)
  (let ((only (environment-text "ONLY" "")))
    (or (string= only "numbers")
        (and (string= only "") (evenp seed)))))

(defun write-worked (seed write-functions level)
  "The parts of a program with the functions that the given function writes."
  (let ((draft (make-draft :source (make-chance (+ (* seed 7919) 5)))))
    (multiple-value-bind (head functions) (funcall write-functions seed draft)
      (loop for (held . samples) in functions
            do (use-function draft held samples))

      (make-worked :head head :level (environment-text "LEVEL" level) :draft draft))))

(defun make-program-of-seed (seed write-functions level)
  (handler-case (make-values-program (write-worked seed write-functions level))
    (unclear () (make-refused-program "Unclear"))
    (missing-name () (make-refused-program "KeyError"))
    (no-answer (fault) (make-refused-program (no-answer-name fault)))))

(defun judge-printed (lines level wanted places)
  "What the first line is that differs, with the place of its value."
  (or (loop for want in wanted
            for line in lines
            for place in places
            unless (string= want line)
              return (format nil "~a: ~a wants ~a and has ~a"
                             level place (cut-text want 80) (cut-text line 80)))
      (unless (= (length wanted) (length lines))
        (format nil "~d lines wanted and ~d there" (length wanted) (length lines)))))

(defun make-values-program (worked)
  (let* ((draft (worked-draft worked))
         (level (worked-level worked))
         (wanted (reverse (draft-wanted draft)))
         (places (reverse (draft-places draft))))
    (make-program :text (print-program-text draft (worked-head worked))
                  :wanted wanted
                  :proof level
                  :most-faults 2
                  :target (environment-text "TARGET")
                  :answers-on-output t
                  :shared-files '("build.ves" "show.ves")
                  :exit-code 0
                  ;; V1703 says that a check line does not hold.
                  :wrong-codes '("V1703")
                  :judge (lambda (lines) (judge-printed lines level wanted places)))))

(defun make-refused-program (name)
  "The reference has no answer for some programs."
  (make-program :untried (list :refused name)))

(defun write-program (seed)
  (cond
    ((is-numbers-seed seed)
     (make-program-of-seed seed #'write-number-functions
                           (elt *levels* (mod (floor seed 2) 3))))
    (*write-parts* (make-program-of-seed seed *write-parts* "Flow"))
    (t (make-program
        :untried (list :skipped "the functions on lists and records need expressions")))))
