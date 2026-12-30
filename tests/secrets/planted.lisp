;;;; Plants one mistake at a time in the compiler and checks that a test finds it.

(load (merge-pathnames "load.lisp" *load-truename*))

(defpackage :planted-secrets
  (:use :cl :ves-base :secret-tests :changed-compilers))

(in-package :planted-secrets)

(defparameter *mistakes-file* (join-path (this-folder) "mistakes.lisp"))

(defstruct mistake
  "The test has to give a complaint in which the sign stands."
  name
  test
  sign
  changes)

(defun read-mistakes ()
  (with-open-file (stream *mistakes-file* :external-format :utf-8)
    (loop for form = (read stream nil)
          while form
          collect (destructuring-bind (name test sign . changes) form
                    (make-mistake :name name :test test :sign sign :changes changes)))))

(defun choose-mistakes (names)
  (let ((mistakes (read-mistakes)))
    (if names
        (loop for name in names
              collect (or (find name mistakes :key #'mistake-name :test #'string=)
                          (error "there is no mistake ~a" name)))
        mistakes)))

(defun find-sign (mistake complaints)
  (find-if (lambda (complaint) (contains (mistake-sign mistake) complaint)) complaints))

(defun try-mistake (compiler mistake)
  "NIL when the test finds the mistake."
  (with-work-folder (folder)
    (let* ((changed-compiler (make-changed-compiler compiler folder (mistake-changes mistake)))
           (complaints (nth-value 1 (funcall (find-test (mistake-test mistake))
                                             changed-compiler)))
           (found (find-sign mistake complaints)))
      (cond
        (found (print-line "~a: ~a" (mistake-name mistake) (cut-text found 200))
               nil)
        (t (format nil "~a does not find it, with ~d other finds~@[, such as ~a~]"
                   (mistake-test mistake)
                   (length complaints)
                   (first complaints)))))))

(defun main (&key words)
  (let ((compiler (find-compiler)))
    (report-tally (check-all (lambda (mistake) (try-mistake compiler mistake))
                             (choose-mistakes words)
                             :jobs 1
                             :name #'mistake-name)
                  "mistakes are found")))

(run-driver #'main
            :about "Tests the tests. VES names a compiler that builds this source."
            :words "[name of a mistake] ..., else all of them")
