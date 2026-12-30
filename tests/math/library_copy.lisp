;;;; A copy of the compiler and its library with a module of the tests, and what runs its programs.
(defpackage :library-copy
  (:use :cl :ves-base)
  (:export #:build-project #:copy-library #:find-runner #:list-targets))

(in-package :library-copy)

(defparameter *parts* '("core" "stdlib" "targets" "chips" "boards"))
(defparameter *build-seconds* 300)

(defparameter *runners*
  '(("LinuxX86_64")
    ("LinuxArm64" "qemu-aarch64")
    ("LinuxRISCV64" "qemu-riscv64")
    ("LinuxRISCV32" "qemu-riscv32")
    ("LinuxThumb" "qemu-arm")))

(defun list-targets ()
  (mapcar #'first *runners*))

(defun find-runner (target)
  "The words that stand before a program of the target, or NIL."
  (rest (assoc target *runners* :test #'string=)))

(defun copy-library (target module library)
  "Copies the compiler and the library, and gives the path of the compiler. A module that calls the
system has to be a part of the library."
  (let ((compiler (join-path target "build" "ves")))
    (make-folder (join-path target "build"))
    (copy-file (find-compiler) compiler)

    (dolist (part *parts*)
      (let ((source (join-path library part)))
        (when (is-folder source)
          (copy-folder source (join-path target part)))))

    (copy-file module (join-path target "core" (base-name module)))

    compiler))

(defun build-project (compiler folder)
  "The path of the program, or NIL and the first lines of what the compiler said."
  (let* ((outcome (run-program (list compiler folder)
                               :stack :unlimited
                               :seconds *build-seconds*
                               :join-errors t))
         (program (join-path folder "build" "program"))
         (lines (split-lines (outcome-output outcome))))
    (if (and (has-succeeded outcome) (is-file program))
        program
        (values nil (format nil "~{~A~^~%~}" (subseq lines 0 (min 12 (length lines))))))))
