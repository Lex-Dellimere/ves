;;;; The part library: f32 and f64 for chips without a float unit.
(defpackage :float-library
  (:use :cl :ves-base :formats :exact :native-exact :float-bench :float-cases :float-jobs)
  (:export #:check-library))

(in-package :float-library)

(defparameter *common-operations* "asmdqrlteuiznbf")

(defun list-operations (size)
  "The conversions to whole numbers of 32 bits have capital letters."
  (concatenate 'string *common-operations* (if (= size 4) "XY" "xy")))

(defun list-fitting-wholes (operation size)
  "The hard whole numbers that a type of so many bytes holds."
  (let ((limit (ash 1 (* 8 size))))
    (remove-if-not (lambda (word)
                     (if (char= operation #\u)
                         (< word limit)
                         (<= (- (/ limit 2)) (signed-word word) (1- (/ limit 2)))))
                   (hard-wholes))))

(defun choose-pairs (job form)
  (cond ((is-whole-operand job)
         (pair-alone (list-fitting-wholes (job-operation job) (format-size form))))
        ((find (job-operation job) "asmdrlte")
         (list-pairs (hard-values form)))
        (t
         (pair-alone (hard-values form)))))

(defun choose-styles (job form)
  "The letters of unit/random_cases.c for the operands of a job."
  (let ((is-single (= (format-size form) 4)))
    (case (job-operation job)
      ((#\n #\b) "")
      (#\u (if is-single "h" "w"))
      (#\i (if is-single "g" "w"))
      (t "en"))))

(defun check-arithmetic (bench form)
  (let ((size (format-size form)))
    (loop for operation across (list-operations size)
          for job = (make-job :operation operation :size size)
          do (check-against-exact bench job (choose-pairs job form) "library")
             (loop for style across (choose-styles job form)
                   do (check-with-unit bench
                                       "check"
                                       "library"
                                       (job-text job)
                                       (make-unit-cases bench style size))))))

(defun draw-values (bench operation form chance)
  "Hard values and random ones for a conversion."
  (if (find operation "jk")
      (append (hard-wholes)
              (loop repeat (count-small bench)
                    collect (draw-word chance)))
      (append (hard-values form)
              (loop repeat (count-small bench)
                    collect (draw-short-fraction form chance 66 66)))))

(defun describe-conversion (value given wanted)
  (format nil "0x~(~X~) gives 0x~(~X~), exact is 0x~(~X~)" value given wanted))

(defun check-conversion (bench operation size chance)
  "Tests the conversions that take only numbers known to fit."
  (let* ((form (format-of-size (if (find operation "gh") 4 size)))
         (cases (loop for value in (draw-values bench operation form chance)
                      for wanted = (nearest-result operation value size)
                      when wanted
                        collect (cons value wanted)))
         (job (make-job :operation operation :size size))
         (path (write-pairs bench (pair-alone (mapcar #'car cases))))
         (words (read-words (ask-program bench "library" (job-text job) path)))
         (wrong-lines (loop for (value . wanted) in cases
                            for index from 0 by 2
                            for given = (word-at words index)
                            unless (= given wanted)
                              collect (describe-conversion value given wanted))))
    (note-wrong-lines bench
                      (format nil "library ~A~D against fractions" operation size)
                      (length cases)
                      wrong-lines)))

(defun check-library (bench)
  (find-program bench "proof")

  (dolist (form (all-formats))
    (check-arithmetic bench form))

  (loop with chance = (start-chance bench 31)
        for (size operations) in '((4 "pv") (8 "pvjkgh"))
        do (loop for operation across operations
                 do (check-conversion bench operation size chance))))
