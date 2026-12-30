;;;; Small projects for this computer, and what the compiler says of them.

(defpackage :small-projects
  (:use :cl :ves-base)
  (:export #:*good-main* #:read-source #:read-settings #:write-files #:write-project
           #:find-built-program #:run-ves #:join-outputs #:list-odd-start))

(in-package :small-projects)

(defparameter *sources* (join-path (this-folder) "sources"))

(defparameter *good-main*
  (format nil "reactor Main {~%    on start {~%        Linux::exit(0)~%    }~%}~%"))

(defun read-source (name)
  (read-text (join-path *sources* name)))

(defun read-settings (&key (target "LinuxX86_64") (proof "Flow"))
  "The build.ves that the small programs share."
  (let ((text (read-text (project-path "tests/programs/shared/build.ves"))))
    (replace-once (replace-once text "target = LinuxX86_64" (format nil "target = ~A" target))
                  "proof = Flow"
                  (format nil "proof = ~A" proof))))

(defun write-files (folder &rest names-and-contents)
  "The contents are texts or bytes."
  (loop for (name content) on names-and-contents by #'cddr
        for path = (join-path folder name)
        do (if (stringp content)
               (write-text path content)
               (write-bytes path content)))

  folder)

(defun write-project (folder settings main)
  (write-files folder "build.ves" settings "src/main.ves" main))

(defun find-built-program (folder)
  (join-path folder "build/program"))

(defun run-ves (words &rest options)
  "The options are those of run-program."
  (apply #'run-program (cons (find-compiler) words) options))

(defun join-outputs (outcome)
  (join-texts (list (outcome-output outcome) (outcome-errors outcome))))

(defun list-odd-start (&rest ways)
  "The words before a program that make it start without something. See start_oddly.lisp."
  (append (list "sbcl" "--script" (join-path (this-folder) "start_oddly.lisp"))
          ways
          '("--")))
