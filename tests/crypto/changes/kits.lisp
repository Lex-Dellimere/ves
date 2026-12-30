;;;; Copies of the compiler and the library, in each of which one module at a time is changed.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :builds (merge-pathnames "../runs/builds.lisp" *load-truename*))
(require :library-copy (merge-pathnames "../runs/library_copy.lisp" *load-truename*))
(require :finder (merge-pathnames "finder.lisp" *load-truename*))
(require :library (merge-pathnames "library.lisp" *load-truename*))

(defpackage :kits
  (:use :cl :builds :library-copy :finder :library)
  (:import-from :ves-base #:write-text #:join-path)
  (:export #:open-kits #:with-planted-kit #:build-in-kit))

(in-package :kits)

(defconstant +most-build-seconds+ 60)

(defstruct (kit (:constructor make-kit (number folder compiler target)))
  number folder compiler target)

(defstruct (shelf (:constructor make-shelf (kits)))
  "The kits that no job holds."
  kits (lock (sb-thread:make-mutex)))

(defun open-kit (number target)
  (let ((folder (copy-library (work-path "changes" (format nil "library_~D" number)))))
    (make-kit number folder (copy-compiler folder) target)))

(defun open-kits (count target)
  "There must be as many kits as jobs that run at a time."
  (make-shelf (loop for number below count
                    collect (open-kit number target))))

(defun take-kit (shelf)
  (sb-thread:with-mutex ((shelf-lock shelf))
    (pop (shelf-kits shelf))))

(defun put-back-kit (shelf kit)
  (sb-thread:with-mutex ((shelf-lock shelf))
    (push kit (shelf-kits shelf))))

(defun write-source (kit source text)
  (write-text (join-path (kit-folder kit) "stdlib/crypto" (source-path source)) text))

(defun call-with-planted-kit (shelf planted function)
  "The kit holds the change while the function runs with it."
  (let* ((kit (take-kit shelf))
         (source (planted-source planted))
         (text (source-text source)))
    (unwind-protect
         (progn
           (write-source kit source (apply-change text (planted-change planted)))
           (funcall function kit))
      (write-source kit source text)
      (put-back-kit shelf kit))))

(defmacro with-planted-kit ((kit shelf planted) &body body)
  `(call-with-planted-kit ,shelf ,planted (lambda (,kit) ,@body)))

(defun build-in-kit (kit group &key (proof "Flow"))
  "Gives the path of the program, or nil, and the messages."
  (compile-group group (kit-target kit)
                 :use (format nil "changes_~D" (kit-number kit))
                 :proof proof
                 :compiler (kit-compiler kit)
                 :seconds +most-build-seconds+))

(provide :kits)
