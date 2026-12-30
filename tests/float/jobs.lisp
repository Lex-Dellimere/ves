;;;; The jobs of the programs compiler and library, and their check against exact fractions.
(defpackage :float-jobs
  (:use :cl :ves-base :formats :exact :float-bench)
  (:export #:check-against-exact #:is-rounded #:is-simple #:is-single-operand #:is-whole-operand
           #:job-operation #:job-text #:list-jobs #:make-job))

(in-package :float-jobs)

(defparameter *rounded* "asmdqzuixy")
(defparameter *simple* "nbo")

(defstruct job
  "A letter for the operation, the bytes of the float and one of :nearest, :down and :up."
  operation
  size
  (rounding :nearest))

(defun job-text (job)
  "The word that the programs take, such as a4n."
  (format nil "~A~D~A"
          (job-operation job)
          (job-size job)
          (ecase (job-rounding job)
            (:nearest "n")
            (:down "d")
            (:up "u"))))

(defun is-simple (job)
  "Whether the operation only changes the sign, so that no float unit has to judge it."
  (find (job-operation job) *simple*))

(defun is-whole-operand (job)
  "Whether the operation starts from a whole number."
  (find (job-operation job) "ui"))

(defun is-single-operand (job)
  (find (job-operation job) "qzxynbo"))

(defun list-roundings (operation)
  (if (or (find operation *rounded*) (char= operation #\c))
      '(:nearest :down :up)
      '(:nearest)))

(defun list-jobs (operations size)
  (loop for operation across operations
        append (loop for rounding in (list-roundings operation)
                     collect (make-job :operation operation :size size :rounding rounding))))

(defun describe-wrong (pair given fits wanted wanted-fits)
  (format nil "0x~(~X~) 0x~(~X~) gives 0x~(~X~) ~D, exact is 0x~(~X~) ~D"
          (car pair) (cdr pair) given fits wanted wanted-fits))

(defun judge-pair (job pair given fits)
  "NIL, or a line that says what is wrong."
  (multiple-value-bind (wanted wanted-fits)
      (exact-result (job-operation job)
                    (car pair)
                    (cdr pair)
                    (format-of-size (job-size job))
                    (job-rounding job))
    (unless (and (= given wanted) (= fits wanted-fits))
      (describe-wrong pair given fits wanted wanted-fits))))

(defun check-against-exact (bench job pairs &optional (name "compiler"))
  (let* ((cases (write-pairs bench pairs))
         (words (read-words (ask-program bench name (job-text job) cases)))
         (wrong-lines (loop for pair in pairs
                            for index from 0 by 2
                            for line = (judge-pair job
                                                   pair
                                                   (word-at words index)
                                                   (word-at words (1+ index)))
                            when line
                              collect line)))
    (note-wrong-lines bench
                      (format nil "~A ~A against fractions" name (job-text job))
                      (length pairs)
                      wrong-lines)))
