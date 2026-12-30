;;;; Builds programs that misuse the library and checks that the compiler refuses each one.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :misuses (merge-pathnames "refusals/misuses.lisp" *load-truename*))
(require :owner-misuses (merge-pathnames "refusals/owners.lisp" *load-truename*))
(require :seal-misuses (merge-pathnames "refusals/seals.lisp" *load-truename*))
(require :firmware-misuses (merge-pathnames "refusals/firmware.lisp" *load-truename*))

(defpackage :refusals
  (:use :cl :ves-base :builds :misuses :owner-misuses :seal-misuses :firmware-misuses)
  (:import-from :ves-base/patterns #:find-matches))

(in-package :refusals)

(defun list-misuses ()
  (append (list-owner-misuses)
          (list-seal-misuses)
          (list-firmware-misuses)))

(defun list-modules (lines)
  "The modules of the library that the lines name."
  (let ((named (loop for (nil name) in (find-matches "\\b([A-Z]\\w*)::" (join-texts lines " "))
                     collect name)))
    (sort (remove "Linux" (remove-duplicates named :test #'string=) :test #'string=)
          #'string<)))

(defun write-program (lines)
  (format nil "~{use Crypto::~A~%~}~%reactor Main {~%    on start {~%~{        ~A~%~}    }~%}~%"
          (list-modules lines)
          (append lines (list "Linux::exit(0)"))))

(defun build-lines (folder lines)
  "Whether the build of these lines makes a program, and the codes of its errors."
  (make-empty-folder folder)
  (make-folder (join-path folder "build"))
  (copy-file (test-path "shared/build.ves") (join-path folder "build.ves"))
  (write-text (join-path folder "src/main.ves") (write-program lines))

  (multiple-value-bind (program messages) (compile-folder folder)
    (values (and program t)
            (loop for message in (read-messages messages)
                  when (string= (message-kind message) "error")
                    collect (message-code message)))))

(defun check-right-program (misuse folder)
  (multiple-value-bind (is-built codes)
      (build-lines (join-path folder "right") (misuse-right misuse))
    (unless is-built
      (format nil "has a right program that does not build:~{ ~A~}" codes))))

(defun check-wrong-program (misuse folder)
  (multiple-value-bind (is-built codes)
      (build-lines (join-path folder "wrong") (misuse-wrong misuse))
    (cond (is-built "builds")
          ((not (member (misuse-code misuse) codes :test #'string=))
           (format nil "should give ~A and gives~{ ~A~}" (misuse-code misuse) codes)))))

(defun check-misuse (numbered)
  "A complaint, or nil if the compiler refuses the misuse for the right reason."
  (destructuring-bind (number . misuse) numbered
    (let ((folder (work-path "refusals" (format nil "~D" number))))
      (or (check-right-program misuse folder)
          (check-wrong-program misuse folder)))))

(defun main ()
  (let ((numbered (loop for misuse in (list-misuses)
                        for number from 0
                        collect (cons number misuse))))
    (report-tally (check-all #'check-misuse numbered
                             :name (lambda (item) (misuse-name (cdr item))))
                  "kinds of misuse are refused")))

(run-driver #'main
            :about "Builds programs that misuse the library and checks that each one is refused.")
