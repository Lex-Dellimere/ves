;;;; Runs every kind of test at once. Each kind is the driver of that name.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :scripts (merge-pathnames "runs/scripts.lisp" *load-truename*))

(defpackage :all
  (:use :cl :scripts)
  (:import-from :ves-base #:run-driver))

(in-package :all)

(defparameter *kinds-of-groups* '("run" "proofs" "timing" "addresses" "residue" "faults"))

(defparameter *other-kinds*
  '("refusals" "erasing" "boards" "counts" "examples" "updates" "pico2_measure" "chips"))

(defun main (&key words)
  (run-scripts (append (loop for kind in *kinds-of-groups*
                             collect (cons kind words))
                       (mapcar #'list *other-kinds*))))

(run-driver #'main
            :about "Runs every kind of test at once."
            :words "the names of groups, or none for all")
