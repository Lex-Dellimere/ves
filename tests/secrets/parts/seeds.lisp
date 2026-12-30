;;;; The seeds that the tests with random programs try.

(defpackage :secret-seeds
  (:use :cl)
  (:export #:choose-seeds #:list-seeds))

(in-package :secret-seeds)

(defvar *first-seed* 0)

(defvar *seed-count* nil
  "NIL leaves the count to each test.")

(defun choose-seeds (first-seed seed-count)
  (setf *first-seed* first-seed)
  (setf *seed-count* seed-count))

(defun list-seeds (default-count)
  (loop repeat (or *seed-count* default-count)
        for seed from *first-seed*
        collect seed))
