;;;; Checks in the sources that each release function overwrites every secret of its type.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :releases (merge-pathnames "runs/releases.lisp" *load-truename*))

(defpackage :erasing
  (:use :cl :ves-base :releases))

(in-package :erasing)

(defun list-library-types ()
  (loop with library = (project-path "stdlib/crypto")
        for path in (list-files library :pattern "*.ves" :is-deep t)
        append (list-owned-types (read-text (join-path library path)))))

(defun main ()
  (let* ((owned-types (list-library-types))
         (complaints (list-complaints owned-types owned-types)))
    (print-line "~{~A~%~}~D types with a release function were checked"
                complaints (length owned-types))

    (if (and owned-types (null complaints))
        0
        1)))

(run-driver #'main
            :about "Checks that each release function overwrites every secret of its type.")
