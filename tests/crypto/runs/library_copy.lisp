;;;; A copy of the library beside a compiler of its own, for a test that changes modules.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :builds (merge-pathnames "builds.lisp" *load-truename*))

(defpackage :library-copy
  (:use :cl :ves-base :builds)
  (:export #:find-library #:copy-library #:copy-compiler #:find-module #:change-module))

(in-package :library-copy)

(defun find-project ()
  "The project of the compiler, which may be another one than that of the tests."
  (folder-of (folder-of (real-path (find-compiler)))))

(defun find-library ()
  (join-path (find-project) "stdlib/crypto"))

(defun copy-library (folder)
  "Copies all that the compiler reads from its project into an empty folder, and gives the folder."
  (let ((project (find-project)))
    (make-empty-folder folder)

    (dolist (part '("boards" "chips" "core" "stdlib" "targets"))
      (copy-folder (join-path project part) (join-path folder part)))

    folder))

(defun copy-compiler (copy)
  "The compiler takes the library that stands beside it. Gives the path."
  (let ((path (join-path copy "build/ves")))
    (make-folder (folder-of path))
    (copy-file (find-compiler) path)

    path))

(defun find-module (copy name)
  "The path of a module of the crypto library by the name of its file."
  (let* ((folder (join-path copy "stdlib/crypto"))
         (found (list-files folder :pattern name :is-deep t)))
    (unless (= (length found) 1)
      (error "~D modules are named ~A" (length found) name))

    (join-path folder (first found))))

(defun change-module (copy name old new)
  "The old text must stand once in the module."
  (let ((path (find-module copy name)))
    (write-text path (replace-once (read-text path) old new))))

(provide :library-copy)
