;;;; Builds a program that calls every function of functions.txt at the level Errors, where the
;;;; compiler has to prove that no check is left for run time.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "library_copy" "functions")

(defpackage :math-proof
  (:use :cl :ves-base :library-copy :math-functions))

(in-package :math-proof)

(defparameter *settings* (project-path "tests" "programs" "shared" "build.ves"))

(defun last-part (module)
  (car (last (split-text module "::"))))

(defun list-modules (functions)
  "One module for each last part of a name, since two such uses would clash."
  (remove-duplicates (sort (remove-duplicates (mapcar #'function-module functions) :test #'string=)
                           #'string<)
                     :key #'last-part
                     :test #'string=
                     :from-end t))

(defun choose-input (function)
  "The lowest input of the domain."
  (cond ((string= (function-bits function) "pair") "0, 0")
        ((is-power function) "0, 0")
        ((function-domain function) (first (split-text (first (function-domain function)) "..")))
        (t "0")))

(defun write-call (function)
  (format nil "        Linux::write(out, wrap(~A::~A(~A), u8))"
          (function-module function)
          (function-part function)
          (choose-input function)))

(defun write-program (functions)
  (format nil "~{use ~A~%~}~%reactor Main {~%~A~%~%    on start {~%~{~A~%~}    }~%}~%"
          (list-modules functions)
          "    owns out: Stdout = stdout"
          (append (mapcar #'write-call functions) (list "        Linux::exit(0)"))))

(defun main ()
  (let ((functions (list-functions)))
    (with-work-folder (folder)
      (write-text (join-path folder "build.ves")
                  (replace-text (read-text *settings*) "proof = Flow" "proof = Errors"))
      (write-text (join-path folder "src" "main.ves") (write-program functions))
      (make-folder (join-path folder "build"))

      (multiple-value-bind (program messages) (build-project (find-compiler) folder)
        (print-line "~A" (or messages
                             (format nil "~D functions build at the level Errors"
                                     (length functions))))

        (if program 0 1)))))

(run-driver #'main :about "Builds every kernel of the math library at the level Errors.")
