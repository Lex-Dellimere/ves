;;;; A program that calls a C function from an archive, in a project that an editor has open.

(defpackage :vendor
  (:use :cl :ves-base :workspace)
  (:export #:with-vendor #:*vendor-program* #:*vendor-build* #:make-vendor-project))

(in-package :vendor)

(defparameter *vendor-program* (read-source "vendor.ves"))
(defparameter *vendor-build* (read-source "build_vendor.ves"))

(defun run-tool (&rest words)
  (let ((outcome (run-program words :seconds 60 :join-errors t)))
    (unless (has-succeeded outcome)
      (error "~A fails: ~A" (first words) (outcome-output outcome)))))

(defun make-archive (folder name)
  (let ((source (join-path (this-folder) "sources" (format nil "~A.c" name)))
        (object (join-path folder (format nil "~A.o" name))))
    (make-folder folder)
    (run-tool "gcc" "-O1" "-c" source "-o" object)
    (run-tool "ar" "rcs" (join-path folder (format nil "lib~A.a" name)) object)))

(defun make-vendor-project ()
  "Gives the folder of the project."
  (let ((folder (make-files "build.ves" *vendor-build* *main* *vendor-program*)))
    (dolist (name '("vendor" "more"))
      (make-archive (join-path folder "parts") name))

    folder))

(defmacro with-vendor ((workspace) &body body)
  `(with-workspace (,workspace (make-vendor-project))
     (open-file ,workspace)
     (check-main ,workspace)
     ,@body))
