;;;; Work on many items at the same time.

(defpackage :shared-work
  (:use :cl)
  (:export #:map-at-once))

(in-package :shared-work)

(defun make-counter (end)
  "A function that gives each number below the end once, and then NIL."
  (let ((next 0)
        (lock (sb-thread:make-mutex :name "counter")))
    (lambda ()
      (sb-thread:with-mutex (lock)
        (when (< next end)
          (prog1 next
            (incf next)))))))

(defun map-at-once (function items count)
  "The results of a function in the order of the items. So many of them are worked on at a time."
  (let* ((items (coerce items 'simple-vector))
         (results (make-array (length items) :initial-element nil))
         (take-number (make-counter (length items))))
    (flet ((work ()
             (loop for number = (funcall take-number)
                   while number
                   do (setf (svref results number) (funcall function (svref items number))))))
      (let ((workers (loop repeat count
                           collect (sb-thread:make-thread #'work :name "worker"))))
        (mapc #'sb-thread:join-thread workers)))

    (coerce results 'list)))
