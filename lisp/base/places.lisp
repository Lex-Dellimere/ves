;;;; Where things stand: the driver, the project, and a work folder for one run.

(defpackage :ves-base/places
  (:use :cl :ves-base/files :ves-base/folders)
  (:export #:this-folder #:project-path #:real-path #:with-work-folder))

(in-package :ves-base/places)

(defmacro this-folder ()
  "The path of the folder of the source file in which this form stands."
  (folder-of (sb-ext:native-namestring (or *compile-file-truename* *load-truename*))))

(defparameter *project-folder* (folder-of (folder-of (this-folder))))

(defun project-path (&rest parts)
  "A path below the folder of the whole project, which holds lisp/."
  (apply #'join-path *project-folder* parts))

(defun real-path (path)
  "The full path without links and dots. The file or folder has to exist."
  (unless (or (is-file path) (is-folder path))
    (error "there is nothing at ~A" path))

  (string-right-trim "/"
                     (sb-ext:native-namestring
                      (truename (sb-ext:parse-native-namestring path)))))

(defun call-with-work-folder (function parent)
  (let ((folder nil))
    (unwind-protect
         (progn
           (sb-sys:without-interrupts
             (setf folder (make-work-folder parent)))

           (funcall function folder))
      (when folder
        (sb-sys:without-interrupts
          (delete-folder folder))))))

(defmacro with-work-folder ((folder &key (parent '(project-path "build" "test_runs"))) &body body)
  "Binds the path of an empty folder, which goes away at the end, also after a fault or Ctrl C."
  `(call-with-work-folder (lambda (,folder) ,@body) ,parent))
