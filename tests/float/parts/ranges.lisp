;;;; The part range: what the compiler knows about the ends of a float after an operation.
(defpackage :float-ranges
  (:use :cl :ves-base :formats :native-exact :float-bench :float-cases)
  (:export #:check-ranges))

(in-package :float-ranges)

(defun keep-numbers (values form)
  (remove-if-not (lambda (bits) (is-number bits form)) values))

(defun draw-ends (form hard chance)
  "Two random numbers, or hard ones when neither random float is a number."
  (destructuring-bind ((one . two)) (draw-pairs form 1 chance)
    (let ((ends (keep-numbers (list one two) form)))
      (subseq (append ends ends hard) 0 2))))

(defun draw-hard-ends (hard chance)
  (list (choose chance hard) (choose chance hard)))

(defun draw-ranges (bench form chance)
  "Pairs of ends in their order, half of them from hard numbers."
  (let ((hard (keep-numbers (hard-values form) form)))
    (loop for index below (* 2 (count-small bench))
          collect (stable-sort (if (oddp index)
                                   (draw-hard-ends hard chance)
                                   (draw-ends form hard chance))
                               #'<
                               :key (lambda (bits) (exact-value bits form))))))

(defun describe-ends (ends)
  (format nil "~{0x~(~X~)~^ ~}" ends))

(defun judge-case (operation case given form)
  "NIL, or a line that says what is wrong."
  (let ((wanted (multiple-value-list (range-result operation case form))))
    (unless (equal given wanted)
      (format nil "~A gives ~A, exact is ~A"
              (describe-ends case)
              (describe-ends given)
              (describe-ends wanted)))))

(defun check-operation (bench operation form cases path)
  (let* ((name (format nil "~A~D" operation (format-size form)))
         (words (read-words (ask-program bench "compiler" (format nil "~An" name) path)))
         (wrong-lines (loop for case in cases
                            for index from 0 by 2
                            for given = (list (word-at words index) (word-at words (1+ index)))
                            for line = (judge-case operation case given form)
                            when line
                              collect line)))
    (note-wrong-lines bench
                      (format nil "compiler range ~A" name)
                      (length cases)
                      wrong-lines)))

(defun draw-cases (bench form chance)
  "Four ends for each case, two for each operand."
  (loop for (one two) on (shuffle chance (draw-ranges bench form chance)) by #'cddr
        collect (append one two)))

(defun check-ranges (bench)
  (let ((chance (start-chance bench 27)))
    (dolist (form (all-formats))
      (let* ((cases (draw-cases bench form chance))
             (path (write-words bench (loop for case in cases
                                            append case))))
        (loop for operation across "1234"
              do (check-operation bench operation form cases path))))))
