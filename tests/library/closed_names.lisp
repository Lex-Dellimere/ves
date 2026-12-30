;;;; Fails when a project may change a device or raw memory through the library without owning it.

;; A function changes a device or memory when it stores by address, runs an instruction of the
;; system, or calls a function that does. A public one needs a parameter with change or take, so
;; that its caller owns what it changes. --all prints every such function, also those with a reason.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :closed-names
  (:use :cl :ves-base :ves-base/patterns))

(in-package :closed-names)

(ves-loader:load-parts "functions" "reasons")

(defparameter *root* (environment-text "ROOT" (project-path "")))

(defun list-functions ()
  (loop for folder in '("core" "stdlib" "targets" "chips")
        for path = (join-path *root* folder)
        append (loop for file in (list-files path :pattern "*.ves" :is-deep t)
                     for place = (folder-of (join-path folder file))
                     append (read-functions place (read-text (join-path path file))))))

(defun is-before (one other)
  (loop for left in (list (ves-function-folder one) (ves-function-module one)
                          (ves-function-name one) (ves-function-parameters one))
        for right in (list (ves-function-folder other) (ves-function-module other)
                           (ves-function-name other) (ves-function-parameters other))
        when (string/= left right)
          return (and (string< left right) t)))

(defun is-open (ves-function)
  "Whether a project may call it without owning what it changes."
  (and (ves-function-is-public ves-function)
       (not (find-match "\\b(change|take) " (ves-function-parameters ves-function)))))

(defun find-reason (ves-function)
  (rest (assoc (name-function ves-function) *reasons* :test #'string=)))

(defun print-function (ves-function)
  (print-line "~A ~A(~A): ~A"
              (ves-function-folder ves-function)
              (name-function ves-function)
              (ves-function-parameters ves-function)
              (or (find-reason ves-function) "changes what its caller need not own")))

(defun main (&key all)
  (let* ((functions (list-functions))
         (opened (sort (remove-if-not #'is-open (find-changing functions)) #'is-before))
         (wrong (remove-if #'find-reason opened)))
    (mapc #'print-function (if all opened wrong))
    (print-line "~D functions of the library, ~D open to projects by mistake"
                (length functions) (length wrong))

    (if (or wrong (null functions)) 1 0)))

(run-driver #'main
            :about "Looks for functions that change what their caller does not own."
            :options '(("--all" :flag nil "print also the functions that have a reason")))
