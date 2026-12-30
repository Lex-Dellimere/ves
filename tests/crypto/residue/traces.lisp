;;;; Tells where two runs with two secrets hold parts of them.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :stops (merge-pathnames "../runs/stops.lisp" *load-truename*))
(require :searching (merge-pathnames "searching.lisp" *load-truename*))
(require :plain-run (merge-pathnames "plain_run.lisp" *load-truename*))

(defpackage :left-traces
  (:use :cl :groups :stops :searching :plain-run)
  (:export #:find-left-over #:compare-runs))

(in-package :left-traces)

(defconstant +most-shown+ 6)
(defparameter *end* "at the end")

(defun find-left-over (program leftover)
  "A line for each secret that a plain run leaves on its stack."
  (loop with stack = (read-last-stack program (leftover-question leftover))
        for (name . secret) in (leftover-hidden leftover)
        for count = (count-windows stack secret)
        when (plusp count)
          collect (format nil "~A (~D runs of ~D bytes)" name count +window+)))

(defun name-registers (machine places)
  "The registers in which the places lie, each once and in the order of their names."
  (let ((names (loop with known = (machine-names machine)
                     for place in places
                     for number = (floor place (machine-width machine))
                     collect (if (< number (length known))
                                 (elt known number)
                                 "a vector register"))))
    (sort (remove-duplicates names :test #'string=) #'string<)))

(defun join-places (places)
  "Pairs of a first and a last byte, for words that touch or overlap."
  (let ((spans '()))
    (dolist (place places)
      (let ((last (+ place (1- +word+))))
        (if (and spans (<= place (1+ (cdr (first spans)))))
            (setf (cdr (first spans)) last)
            (push (cons place last) spans))))

    (nreverse spans)))

(defun describe-span (span stop)
  (destructuring-bind (first . last) span
    (let ((distance (- (+ (stop-low stop) first) (stop-pointer stop))))
      (format nil "~D bytes ~D ~:[above~;below~] sp"
              (1+ (- last first)) (abs distance) (minusp distance)))))

(defun describe-places (registers spans stop)
  (let* ((all (append registers (loop for span in spans
                                      collect (describe-span span stop))))
         (shown (subseq all 0 (min +most-shown+ (length all))))
         (rest (- (length all) (length shown))))
    (format nil "~{~A~^, ~}~:[ and ~D more places~;~]" shown (zerop rest) rest)))

(defun count-in-stop (stop secret)
  (+ (count-windows (stop-stack stop) secret)
     (count-windows (stop-registers stop) secret)))

(defun find-trace (machine one two first second)
  "What one stop of both runs shows of a secret, in words, or nil."
  (let ((registers (find-words (stop-registers one) (stop-registers two) first second))
        (places (find-words (stop-stack one) (stop-stack two) first second)))
    (if (or registers places)
        (describe-places (name-registers machine registers) (join-places places) one)
        (let ((count (count-in-stop one first)))
          (when (and (plusp count) (plusp (count-in-stop two second)))
            (format nil "~D times ~D bytes in a row" count +window+))))))

(defun list-traces (machine left right first second)
  "Pairs of a moment and what it shows, for the moments that show something."
  (loop for one in left
        for two in right
        for trace = (find-trace machine one two first second)
        when trace
          collect (cons (stop-moment one) trace)))

(defun describe-traces (name traces)
  "Where a secret is left first, and where it is at the end."
  (let ((told (cons (first traces)
                    (remove *end* (rest traces) :key #'car :test-not #'string=))))
    (format nil "~A, ~{~A~^; ~}" name
            (loop for (moment . trace) in told
                  collect (format nil "~A: ~A" moment trace)))))

(defun compare-runs (program target leftover again)
  "A line for each secret that is left. again holds the same question with other secrets."
  (flet ((run (leftover)
           (list-stops program target (leftover-question leftover) (leftover-functions leftover))))
    (let ((left (run leftover))
          (right (run again)))
      (if (equal (mapcar #'stop-moment left) (mapcar #'stop-moment right))
          (loop for (name . first) in (leftover-hidden leftover)
                for second = (cdr (assoc name (leftover-hidden again) :test #'string=))
                for traces = (list-traces (find-machine target) left right first second)
                when traces
                  collect (describe-traces name traces))
          (list "the two secrets lead to different stops")))))

(provide :left-traces)
