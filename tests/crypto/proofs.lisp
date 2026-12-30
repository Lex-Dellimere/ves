;;;; Lists the lines of the library that the compiler has not proven at the proof level Errors.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :unproven (merge-pathnames "runs/unproven.lisp" *load-truename*))

(defpackage :proofs
  (:use :cl :builds :unproven)
  (:import-from :ves-base #:run-jobs #:run-driver #:print-line #:contains)
  (:import-from :ves-base/patterns #:find-matches))

(in-package :proofs)

(defparameter *mistake*
  "error\\[(?!V0306|V0501|V0502|V0504|V0508)(V\\d+)\\]: (.+)\\nat (\\S+)"
  "An error that is no missing proof.")

(defparameter *counted* " functions of "
  "What the compiler prints about each program that it went through.")

(defun ask-compiler (group use proof)
  (nth-value 1 (compile-group group "LinuxX86_64" :use use :proof proof)))

(defun check-group (group)
  "Prints what is not proven and gives whether all is."
  (let* ((messages (ask-compiler group "proofs" "Errors"))
         (mistakes (find-matches *mistake* messages))
         (unproven (list-unproven messages)))
    (cond ((and (null mistakes)
                (contains *counted* (ask-compiler group "proofs_flow" "Flow"))
                (or (contains *counted* messages) (contains "error[" messages)))
           (print-line "~12A ~D unproven lines in the library~{~%    ~A~}"
                       group (length unproven) unproven)
           (null unproven))
          (t
           (print-line "~12A does not compile, so nothing is known:~{ ~A~}"
                       group (mapcar #'first mistakes))
           nil))))

(defun main (&key words)
  (if (every #'identity (run-jobs #'check-group (choose-groups words)))
      0
      1))

(run-driver #'main
            :about "Lists the lines of the library that are not proven at the proof level Errors."
            :words "the names of groups, or none for all")
