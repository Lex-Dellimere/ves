;;;; Puts the named Quicklisp and the libraries of the tests into the home folder of a user.

;; install_quicklisp.lisp HOME DIST SHA256 [USER]

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(defpackage :install-quicklisp
  (:use :cl :ves-base))

(in-package :install-quicklisp)

(defparameter *installer-address* "https://beta.quicklisp.org/quicklisp.lisp")

(defparameter *client-version* "2021-02-13")

(defparameter *libraries* '("cl-ppcre" "com.inuoe.jzon"))

(defparameter *tries* 3)

(defparameter *pause-seconds* 20)

(defstruct target
  home
  dist
  sha256
  user)

(defun try-repeatedly (what attempt)
  (loop for number from 1 to *tries*
        do (when (funcall attempt)
             (return t))

           (print-line "~A failed at try ~D of ~D" what number *tries*)

           (when (< number *tries*)
             (sleep *pause-seconds*))))

(defun run-shown (words)
  (let ((outcome (run-program words :join-errors t)))
    (write-string (outcome-output outcome))
    (finish-output)

    (has-succeeded outcome)))

(defun find-quicklisp-folder (target)
  (join-path (target-home target) "quicklisp/"))

(defun is-installed (target)
  (is-file (join-path (find-quicklisp-folder target) "setup.lisp")))

(defun run-lisp (target &rest words)
  "Runs SBCL with the home of the target, as its user if it names one."
  (let ((user (target-user target)))
    (run-shown (append (when user
                         (list "runuser" "-u" user "--"))
                       (list "env" (format nil "HOME=~A" (target-home target)))
                       (list "sbcl" "--non-interactive")
                       words))))

(defun take-ownership (target)
  "A folder that comes from the cache has to belong to the user again."
  (let ((user (target-user target))
        (folder (find-quicklisp-folder target)))
    (when (and user (is-folder folder))
      (unless (run-shown (list "chown" "-R" (format nil "~A:" user) folder))
        (error "~A was not given to ~A" folder user)))))

(defun download-installer (path)
  (try-repeatedly "the download of quicklisp.lisp"
                  (lambda ()
                    (run-shown (list "curl" "-sSfL" "-o" path *installer-address*)))))

(defun find-sha256 (path)
  (first (split-words (outcome-output (run-program (list "sha256sum" path))))))

(defun spell-install-form (target)
  (format nil "(quicklisp-quickstart:install :path ~S :client-version ~S :dist-url ~S)"
          (find-quicklisp-folder target)
          *client-version*
          (format nil "http://beta.quicklisp.org/dist/quicklisp/~A/distinfo.txt"
                  (target-dist target))))

(defun install-once (target installer)
  "Removes what a try before this one left, and installs."
  (let ((folder (find-quicklisp-folder target)))
    (when (is-folder folder)
      (delete-folder folder))

    (run-lisp target "--load" installer "--eval" (spell-install-form target))))

(defun install-client (target)
  (let ((installer (join-path (target-home target) "quicklisp.lisp")))
    (unless (download-installer installer)
      (error "quicklisp.lisp was not downloaded"))

    (unless (equal (find-sha256 installer) (target-sha256 target))
      (error "quicklisp.lisp has the sha256 ~A, and ~A is needed"
             (find-sha256 installer) (target-sha256 target)))

    (unless (try-repeatedly "the installation" (lambda () (install-once target installer)))
      (error "Quicklisp was not installed"))))

(defun load-libraries (target)
  (run-lisp target
            "--load" (join-path (find-quicklisp-folder target) "setup.lisp")
            "--eval" (format nil "(ql:quickload (list~{ ~S~}))" *libraries*)))

(defun main (&key words)
  (destructuring-bind (home dist sha256 &optional user) words
    (let ((target (make-target :home home :dist dist :sha256 sha256 :user user)))
      (take-ownership target)

      (unless (is-installed target)
        (install-client target))

      (if (try-repeatedly "the loading of the libraries" (lambda () (load-libraries target)))
          0
          1))))

(run-driver #'main
            :about "Puts the named Quicklisp and the libraries of the tests into a home folder."
            :words "HOME DIST SHA256 [USER]")
