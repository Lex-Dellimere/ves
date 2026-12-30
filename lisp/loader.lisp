;;;; Loads Lisp files from build/lisp, where a compiled file stands for each state of its source.

(defpackage :ves-loader
  (:use :cl)
  (:export #:load-system #:load-parts))

(in-package :ves-loader)

(defvar *lisp-folder* (make-pathname :name nil :type nil :defaults *load-truename*))
(defvar *compiled-folder* (merge-pathnames "../build/lisp/" *lisp-folder*))
(defvar *loaded-systems* nil)

(defvar *stamp* (lisp-implementation-version)
  "Stands for all that is loaded. A file may use what came before it, so it is part of its name.")

(defun make-stamp (source)
  (with-open-file (stream source)
    (format nil "~36R" (sxhash (format nil "~A ~A ~D ~D"
                                       *stamp*
                                       (namestring source)
                                       (file-write-date stream)
                                       (file-length stream))))))

(defun find-compiled (name stamp)
  (merge-pathnames (make-pathname :name (format nil "~A-~A" name stamp) :type "fasl" :version nil)
                   *compiled-folder*))

(defun load-compiled (name source compile)
  "Loads the compiled file for the source as it is. If there is none, the function makes it first."
  (let* ((stamp (make-stamp source))
         (compiled (find-compiled name stamp)))
    (unless (load compiled :if-does-not-exist nil)
      (load (merge-pathnames "compiler.lisp" *lisp-folder*))
      (setf stamp (funcall (intern "COMPILE-ONCE" :ves-compiler) name source compile)))

    (setf *stamp* stamp)))

(defun load-source (source)
  (load-compiled (pathname-name source) source :file))

(defun load-library (name)
  "A library that Quicklisp has installed. It is fetched by hand, never from here."
  (let ((installed (merge-pathnames
                    (format nil "quicklisp/dists/quicklisp/installed/systems/~A.txt" name)
                    (user-homedir-pathname))))
    (unless (probe-file installed)
      (error "the library ~A is missing. (ql:quickload ~S) in sbcl fetches it" name name))

    (load-compiled name installed :library)))

(defun read-systems (name)
  "The definitions in the file of the system. The one of name/part stands in the file of name."
  (let ((file (merge-pathnames
               (make-pathname :name (subseq name 0 (position #\/ name)) :type "asd")
               *lisp-folder*)))
    (when (probe-file file)
      (with-open-file (stream file)
        (let ((*package* (find-package :ves-loader)))
          (loop for definition = (read stream nil)
                while definition
                collect (rest definition)))))))

(defun load-needed (name)
  (cond ((keywordp name) (require name))
        ((read-systems name) (load-system name))
        (t (load-library name))))

(defun load-system (name)
  "Loads a system of lisp/ with all that it needs, if it is not loaded yet."
  (unless (member name *loaded-systems* :test #'string=)
    (destructuring-bind (&key depends-on (pathname ".") components &allow-other-keys)
        (rest (assoc name (read-systems name) :test #'string=))
      (mapc #'load-needed depends-on)

      (loop for (nil file) in components
            do (load-source (merge-pathnames (format nil "~A/~A.lisp" pathname file)
                                             *lisp-folder*))))

    (push name *loaded-systems*)))

(defun load-parts (&rest names)
  "Loads files that stand beside the driver, given without .lisp, in this order."
  (dolist (name names)
    (load-source (merge-pathnames (format nil "~A.lisp" name) *load-truename*))))
