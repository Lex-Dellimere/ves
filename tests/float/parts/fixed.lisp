;;;; The part fixed: the fixed point types of Ves.
(defpackage :float-fixed
  (:use :cl :ves-base :exact :fixed-cases :float-bench :float-cases)
  (:export #:check-fixed))

(in-package :float-fixed)

(defparameter *ends*
  '(0 1 2 3 #x3FFF #x4000 #x4001 #x7FFF #x8000 #x8001 #xC000 #xFFFF #x10000 #x18000 #x28000
    #x3FFFFFFF #x40000000 #x7FFFFFFF #x80000000 #x80000001 #xC0000000 #xFFFF8000 #xFFFFFFFF
    #xFFFE8000))

(defun draw-operand (chance)
  (let ((word (draw-bits chance 32)))
    (ash word (- (draw-below chance 20)))))

(defun draw-operands (bench chance)
  "Pairs whose second word is no zero in its low half, since the jobs divide by it."
  (remove-if (lambda (pair) (zerop (ldb (byte 16 0) (cdr pair))))
             (append (list-pairs *ends*)
                     (loop repeat (count-small bench)
                           collect (let ((one (draw-operand chance)))
                                     (cons one (draw-operand chance)))))))

(defun judge-pair (job pair given)
  "NIL, or a line that says what is wrong."
  (destructuring-bind (one . two) pair
    (let ((wanted (fixed-result job one two)))
      (unless (= given wanted)
        (format nil "0x~(~X~) 0x~(~X~) gives ~D, exact is ~D" one two given wanted)))))

(defun check-job (bench job pairs path)
  (let* ((words (read-words (ask-program bench "fixed" (string (fixed-job-letter job)) path)))
         (wrong-lines (loop for pair in pairs
                            for index from 0
                            for line = (judge-pair job pair (signed-word (word-at words index)))
                            when line
                              collect line)))
    (note-wrong-lines bench
                      (format nil "fixed ~A" (fixed-job-name job))
                      (length pairs)
                      wrong-lines)))

(defun check-fixed (bench)
  (let* ((pairs (draw-operands bench (start-chance bench 28)))
         (path (write-pairs bench pairs)))
    (dolist (job (fixed-jobs))
      (check-job bench job pairs path))))
