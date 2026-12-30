;;;; Builds the test programs. VES names another compiler and WORK another work folder.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :builds
  (:use :cl :ves-base)
  (:export #:test-path #:work-path #:make-empty-folder #:choose-groups #:compile-folder
           #:compile-group #:build-group))

(in-package :builds)

(defparameter *tests* (folder-of (this-folder)))

(defun test-path (&rest parts)
  "A path below tests/crypto."
  (apply #'join-path *tests* parts))

(defun work-path (&rest parts)
  (apply #'join-path (environment-text "WORK" (project-path "build/crypto/tries/tests")) parts))

(defun make-empty-folder (path)
  (when (is-folder path)
    (delete-folder path))

  (make-folder path))

(defun choose-groups (words)
  "The named groups, or all."
  (or words
      (loop for name in (list-files (test-path "groups") :pattern "*.lisp")
            collect (base-name name ".lisp"))))

(defun compile-folder (folder &key (compiler (find-compiler)) seconds)
  "Builds the project in a folder. Gives the path of the program, or nil, and the messages."
  (let ((outcome (run-program (list compiler folder "all")
                              :stack :unlimited
                              :join-errors t
                              :seconds seconds))
        (program (join-path folder "build/program")))
    (values (when (and (is-file program) (not (outcome-timed-out outcome)))
              program)
            (outcome-output outcome))))

(defun write-settings (folder target proof)
  (let ((settings (read-text (test-path "shared/build.ves"))))
    (write-text (join-path folder "build.ves")
                (replace-once (replace-once settings "LinuxX86_64" target)
                              "proof = Flow"
                              (format nil "proof = ~A" proof)))))

(defun prepare-group (group target use proof)
  "Copies the program of a group into the work folder and gives the folder."
  (let ((folder (work-path use (format nil "~A_~A" group target))))
    (make-empty-folder folder)
    (copy-folder (test-path "programs" group) folder)
    (make-folder (join-path folder "build"))
    (copy-file (test-path "shared/questions.ves") (join-path folder "src/questions.ves"))
    (write-settings folder target proof)

    folder))

(defun compile-group (group target &key (use "vectors") (proof "Flow")
                                     (compiler (find-compiler)) seconds)
  "Gives the path of the program, or nil, and the messages. Each use has a folder of its own."
  (compile-folder (prepare-group group target use proof) :compiler compiler :seconds seconds))

(defun build-group (group target &rest options)
  "Gives the path of the program, and stops if there is none."
  (multiple-value-bind (program messages) (apply #'compile-group group target options)
    (unless program
      (error "~A does not build for ~A:~%~A" group target messages))

    program))

(provide :builds)
