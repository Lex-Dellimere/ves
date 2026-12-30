;;;; The parts hard, unit and exact: the arithmetic of the compiler's own float code.
(defpackage :float-arithmetic
  (:use :cl :ves-base :formats :float-bench :float-cases :float-jobs)
  (:export #:check-exact #:check-hard #:check-unit))

(in-package :float-arithmetic)

(defparameter *judged-by-unit* "asmdqzuixyrlte")
(defparameter *all-operations* "asmdqzuixyrltenbo")

(defun choose-hard-pairs (job values pairs)
  (cond ((is-whole-operand job) (pair-alone (hard-wholes)))
        ((is-single-operand job) (pair-alone values))
        (t pairs)))

(defun check-hard-job (bench job chosen)
  (check-against-exact bench job chosen)

  (unless (is-simple job)
    (check-with-unit bench "check" "compiler" (job-text job) (write-pairs bench chosen))))

(defun check-hard (bench)
  (dolist (form (all-formats))
    (let* ((values (hard-values form))
           (pairs (list-pairs values)))
      (dolist (job (list-jobs *all-operations* (format-size form)))
        (check-hard-job bench job (choose-hard-pairs job values pairs))))))

(defun check-unit (bench)
  (dolist (form (all-formats))
    (dolist (job (list-jobs *judged-by-unit* (format-size form)))
      (loop for style across (if (is-whole-operand job) "w" "en")
            for cases = (make-unit-cases bench style (format-size form))
            do (check-with-unit bench "check" "compiler" (job-text job) cases)))))

(defun draw-wholes (count chance)
  (loop repeat count
        collect (cons (draw-word chance) 0)))

(defun check-exact (bench)
  (let ((chance (start-chance bench 24)))
    (dolist (form (all-formats))
      (let ((pairs (draw-pairs form (count-small bench) chance)))
        (dolist (job (list-jobs *all-operations* (format-size form)))
          (check-against-exact bench
                               job
                               (if (is-whole-operand job)
                                   (draw-wholes (length pairs) chance)
                                   pairs)))))))
