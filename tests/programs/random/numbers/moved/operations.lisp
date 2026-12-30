;;;; The expressions of a function: reads of its parameters and a few operations on them.

(defpackage :moved-operations
  (:use :cl :ves-base/seeded-random :numbers-model)
  (:export #:*kinds* #:part #:make-part #:part-text #:part-work #:part-low #:part-high #:run-part
           #:work-both #:cut-to #:write-pool))

(in-package :moved-operations)

(defparameter *kinds* '("u8" "i8" "u16" "i16" "u32" "i32"))

(defstruct part
  "An expression: its text, what it gives for the values, and its lowest and highest number."
  text
  work
  low
  high)

(defun run-part (part values)
  (funcall (part-work part) values))

(defun make-read (name kind)
  (let ((whole (find-whole-kind kind)))
    (make-part :text name
               :work (lambda (values) (gethash name values))
               :low (number-kind-low whole)
               :high (number-kind-high whole))))

(defun find-kind-of (name parameters)
  (find-whole-kind (cdr (assoc name parameters :test #'string=))))

(defun work-both (function one two)
  (lambda (values)
    (funcall function (run-part one values) (run-part two values))))

(defun combine-pool (mark one two)
  "An exact operator on two operations, or nil when it may not stay in a word."
  (let* ((function (cond ((string= mark "+") #'+)
                         ((string= mark "-") #'-)
                         (t #'*)))
         (ends (loop for left in (list (part-low one) (part-high one))
                     append (loop for right in (list (part-low two) (part-high two))
                                  collect (funcall function left right))))
         (low (reduce #'min ends))
         (high (reduce #'max ends)))
    (unless (or (eq one two)
                (not (fits-word low high))
                (> (reduce #'max (mapcar #'abs ends)) (ash 1 62)))
      (make-part :text (format nil "(~a ~a ~a)" (part-text one) mark (part-text two))
                 :work (work-both function one two)
                 :low low
                 :high high))))

(defun mask-pool (source one kind)
  (let ((mask (choose source (list 1 7 15 100 (number-kind-high kind)))))
    (make-part :text (format nil "(~a & ~d)" (part-text one) mask)
               :work (lambda (values) (logand (run-part one values) mask))
               :low 0
               :high mask)))

(defun cut-to (number kind)
  (cut-bits number (number-kind-bits kind) (number-kind-is-signed kind)))

(defun shift-pool (source mark one kind)
  (let ((distance (draw-range source 1 (number-kind-bits kind))))
    (if (string= mark "<")
        (make-part :text (format nil "(~a << ~d)" (part-text one) distance)
                   :work (lambda (values) (cut-to (ash (run-part one values) distance) kind))
                   :low (number-kind-low kind)
                   :high (number-kind-high kind))
        (make-part :text (format nil "(~a >> ~d)" (part-text one) distance)
                   :work (lambda (values) (ash (run-part one values) (- distance)))
                   :low (ash (part-low one) (- distance))
                   :high (ash (part-high one) (- distance))))))

(defun wrap-pool (source one)
  (let ((kind (find-whole-kind (choose source (append *kinds* '("u64" "i64"))))))
    (make-part :text (format nil "wrap(~a, ~a)" (part-text one) (number-kind-name kind))
               :work (lambda (values) (cut-to (run-part one values) kind))
               :low (number-kind-low kind)
               :high (number-kind-high kind))))

(defun try-operation (source parameters base made)
  "One more operation on the parameters or the first two of the others, or nil."
  (let* ((usable (append base (subseq made 0 (min 2 (length made)))))
         (one (choose source usable))
         (two (choose source usable))
         (mark (choose source '("-" "-" "-" "+" "*" "&" "s" "<" ">" "w")))
         (is-parameter (member one base)))
    (cond
      ((member mark '("+" "-" "*") :test #'string=) (combine-pool mark one two))
      ((and (string= mark "&") is-parameter)
       (mask-pool source one (find-kind-of (part-text one) parameters)))
      ((and (member mark '("<" ">") :test #'string=) is-parameter)
       (shift-pool source mark one (find-kind-of (part-text one) parameters)))
      ((string= mark "w") (wrap-pool source one)))))

(defun write-pool (source parameters)
  "The reads of the parameters, and the operations of one function: a few, so that they come
again and again."
  (let ((base (loop for (name . kind) in parameters
                    collect (make-read name kind)))
        (made '()))
    (loop repeat 60
          while (< (length made) 5)
          do (let ((operation (try-operation source parameters base made)))
               (when operation
                 (setf made (append made (list operation))))))

    (values base made)))

