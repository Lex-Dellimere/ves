;;;; Holds the rounds and the longest time of each loop function in ves report to the model.

(defpackage :loop-figures-judging
  (:use :cl :ves-base :boards :reports :loop-figures-walks :loop-figures-text)
  (:export #:judge-walk-program))

(in-package :loop-figures-judging)

(defparameter *most-cycles-of-a-round* 60
  "A round of these loops reads one item and mixes it in.")

(defparameter *most-cycles-around* 400)

(defun list-rounds-at (shown line)
  (loop for (shown-line . rounds) in shown
        when (eql shown-line line)
          collect rounds))

(defun judge-rounds (walk shown)
  (let ((wanted (most-rounds walk))
        (found (list-rounds-at shown (walk-line walk))))
    (unless (or (null found)
                (every (lambda (rounds) (eql rounds wanted)) found))
      (format nil "~a in line ~d runs ~d rounds at most, and the report says~{ ~a~}"
              (walk-name walk) (walk-line walk) wanted found))))

(defun judge-cycles (walk report)
  (let ((cycles (find-function-cycles report (walk-name walk)))
        (most (+ *most-cycles-around* (* *most-cycles-of-a-round* (most-rounds walk)))))
    (when (and (integerp cycles) (> cycles most))
      (format nil "~a runs ~d rounds at most, and its longest time is ~d cycles"
              (walk-name walk) (most-rounds walk) cycles))))

(defun has-figures (walk report shown)
  "Whether the report names the rounds of the loop and a longest time of its function."
  (and (some #'integerp (list-rounds-at shown (walk-line walk)))
       (integerp (find-function-cycles report (walk-name walk)))))

(defun judge-report (walks report)
  (let* ((shown (list-shown-loops report))
         (complaints (loop for walk in walks
                           for complaint = (or (judge-rounds walk shown)
                                               (judge-cycles walk report))
                           when complaint
                             collect complaint))
         (note (cons (count-if (lambda (walk) (has-figures walk report shown)) walks)
                     (length walks))))
    (if complaints
        (values :wrong (format nil "~{~a~^; ~}" complaints) note)
        (values :right "" note))))

(defun judge-refusal (printed loop-count)
  (let ((found (find-error printed))
        (note (cons 0 loop-count)))
    (if found
        (values :refused (message-code found) note)
        (values :broken (format nil "the compiler: ~a" (cut-text printed 300)) note))))

(defun judge-walk-program (compiler folder walks)
  "The verdict on the program, with the loops that have figures and all of them."
  (write-text (join-path folder "build.ves") *settings*)
  (write-text (join-path folder "src" "main.ves") (print-program walks))

  (let ((build (run-program (list compiler folder) :stack :unlimited :join-errors t :seconds 60)))
    (if (is-file (program-path folder))
        (judge-report walks (read-report compiler folder))
        (judge-refusal (outcome-output build) (length walks)))))
