;;;; Leaves out one check at a time in a copy of the library and asks what must still be right.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :answers (merge-pathnames "runs/answers.lisp" *load-truename*))
(require :library-copy (merge-pathnames "runs/library_copy.lisp" *load-truename*))
(require :plants (merge-pathnames "faults/plants.lisp" *load-truename*))

(defpackage :faults
  (:use :cl :questions :builds :answers :library-copy :plants)
  (:import-from :ves-base #:run-jobs #:run-driver #:print-line #:base-name))

(in-package :faults)

(defconstant +address-size+ 8)
(defconstant +most-shown+ 5)

(defun make-program (plant number)
  "Builds the program of a group with a library that holds the fault."
  (let ((copy (copy-library (work-path "faults" (format nil "library_~D" number)))))
    (change-module copy (plant-module plant) (plant-old plant) (plant-new plant))

    (build-group (plant-group plant) "LinuxX86_64"
                 :use (format nil "faults_~D" number)
                 :compiler (copy-compiler copy))))

(defun ask-planted (plant number questions)
  (let ((answers (ask-questions (make-program plant number) "LinuxX86_64" questions)))
    (unless (= (length answers) (length questions))
      (error "~A: ~D answers to ~D questions" (plant-name plant)
             (length answers) (length questions)))

    answers))

(defun judge-answers (questions answers)
  "What the answers come to, in words, and the names of the wrong ones."
  (let ((wrong (loop for question in questions
                     for answer in answers
                     unless (is-right question answer)
                       collect (question-name question))))
    (values (format nil "~D of ~D answers are right"
                    (- (length questions) (length wrong)) (length questions))
            wrong)))

(defun read-jump (answer)
  "What a loader does with an image: refused, nowhere, storing or started. A jump to nowhere must
give nothing to store."
  (cond ((= (length answer) 1) :refused)
        ((find #xFF answer :end +address-size+ :test #'/=) :started)
        ((find 0 answer :start +address-size+ :test #'/=) :storing)
        (t :nowhere)))

(defun judge-images (questions answers)
  "With a check left out the loader may accept a wrong image, but must not start it."
  (let* ((jumps (mapcar #'read-jump answers))
         (moved (+ (count :nowhere jumps) (count :storing jumps)))
         (wrong (loop for question in questions
                      for jump in jumps
                      when (member jump '(:started :storing))
                        collect (question-name question))))
    (values (format nil "~D refused, ~D sent nowhere, ~D started"
                    (count :refused jumps) moved (count :started jumps))
            (if (zerop moved)
                (cons "no image was sent nowhere" wrong)
                wrong))))

(defun check-plant (numbered)
  "Prints what became of a fault and gives whether the library still answers rightly."
  (destructuring-bind (number . plant) numbered
    (let ((questions (funcall (plant-list-questions plant))))
      (multiple-value-bind (told wrong)
          (funcall (if (plant-has-images plant) #'judge-images #'judge-answers)
                   questions
                   (ask-planted plant number questions))
        (print-line "~A: ~A~{~%    ~A~}" (plant-name plant) told
                    (subseq wrong 0 (min +most-shown+ (length wrong))))

        (and questions (null wrong))))))

(defun choose-plants (groups)
  "Pairs of a number and a fault of these groups."
  (loop for plant in *plants*
        for number from 0
        when (member (plant-group plant) groups :test #'string=)
          collect (cons number plant)))

(defun main (&key words)
  (let ((chosen (choose-plants (choose-groups words))))
    (cond ((null chosen)
           (print-line "no step here is left out, so nothing was checked")
           1)
          ((every #'identity (run-jobs #'check-plant chosen)) 0)
          (t 1))))

(run-driver #'main
            :about "Checks that the library notices when one of its own steps goes wrong."
            :words "the names of groups, or none for all")
