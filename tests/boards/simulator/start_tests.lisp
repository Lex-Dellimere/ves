;;;; What the start of the simulator leaves under build/simulator: sbcl --script start_tests.lisp

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "start.lisp" *load-truename*))

(defpackage :start-tests
  (:use :cl :ves-base))

(in-package :start-tests)

(defun find-ended-process ()
  "The number of a process that is gone."
  (let ((process (sb-ext:run-program "/bin/true" '())))
    (sb-ext:process-pid process)))

(defun name-draft-of (process)
  (format nil "2-5-2-1.draft-~D" process))

(defun check-drafts (folder)
  "Only the draft of a process that is gone goes. NIL, or what is wrong."
  (let ((ended (name-draft-of (find-ended-process)))
        (running (name-draft-of (sb-unix:unix-getpid)))
        (image "2-5-2-1.core"))

    (dolist (name (list ended running image))
      (write-text (join-path folder name) ""))

    (start:delete-left-drafts (pathname (join-path folder image)))

    (let ((left (sort (mapcar #'file-namestring (list-files folder)) #'string<)))
      (unless (equal left (sort (list image running) #'string<))
        (format nil "~{~A~^, ~} stand there" left)))))

(defun main ()
  (with-work-folder (folder)
    (report-tally (check-all (lambda (check) (funcall check folder))
                             '(check-drafts)
                             :jobs 1
                             :name (lambda (check) (string-downcase check)))
                  "checks of the start hold")))

(run-driver #'main :about "Tests the files that the start of the simulator leaves.")
