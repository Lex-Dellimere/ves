;;;; Writes and builds the program that gives a function its inputs and prints the results.
(defpackage :math-kernels
  (:use :cl :ves-base :library-copy :math-functions)
  (:export #:build-kernel))

(in-package :math-kernels)

(defparameter *harness* (join-path (this-folder) "harness"))
(defparameter *shared* (project-path "tests" "programs" "shared"))

(defun is-pair (function)
  (string= (function-bits function) "pair"))

(defun name-call (function)
  "The function as the module calls it, with the last part of its module's name."
  (let ((parts (split-text (function-module function) "::")))
    (format nil "~A::~A" (car (last parts)) (function-part function))))

(defun write-pair-body (function)
  (format nil "    function(first: u32, second: u32) = u32 {~%        ~A(first, second)~%"
          (name-call function)))

(defun write-power-body (function)
  "Both arguments come as words of 64 bits. The second one may be a whole number of 32 bits."
  (let ((is-short (string= (function-width function) "32"))
        (is-whole (string= (function-name function) "power_whole")))
    (format nil "    function(base: u64, exponent: u64) = u64 {~%        ~A(~A, ~A)~%"
            (name-call function)
            (if is-short "wrap(base, u32)" "base")
            (cond (is-whole "wrap(wrap(exponent, u32), i32)")
                  (is-short "wrap(exponent, u32)")
                  (t "exponent")))))

(defun write-ranges (ranges call)
  "Outside of its domain the kernel gives 0, since the function takes no such input."
  (format nil "        when raw {~%~{            ~A~%~}            _ -> 0~%        }~%"
          (loop for range in ranges
                collect (format nil "~A -> ~A(raw)" range call))))

(defun write-body (function)
  (let ((bits (function-bits function))
        (call (name-call function)))
    (format nil "    function(raw: u~A) = u~A {~%~A"
            bits
            bits
            (if (function-domain function)
                (write-ranges (function-domain function) call)
                (format nil "        ~A(raw)~%" call)))))

(defun write-kernel (function)
  (format nil "module Kernel {~%    use ~A~%~%~A    } $ {~%        public~%    }~%}~%"
          (function-module function)
          (cond ((is-pair function) (write-pair-body function))
                ((is-power function) (write-power-body function))
                (t (write-body function)))))

(defun name-harness (function)
  (cond ((is-pair function) "harness_pair.ves")
        ((is-power function) "harness_power.ves")
        (t (format nil "harness~A.ves" (function-bits function)))))

(defun name-main (function)
  "The programs whose inputs come from a file have a main of their own."
  (if (member (function-bits function) '("32" "pair") :test #'string=)
      "main32.ves"
      "main64.ves"))

(defun build-kernel (compiler folder function target)
  "The path of the program, or NIL and what the compiler said."
  (let ((source (join-path folder "src"))
        (settings (read-text (join-path *shared* "build.ves"))))
    (make-folder source)
    (make-folder (join-path folder "build"))
    (copy-file (join-path *harness* (name-main function)) (join-path source "main.ves"))
    (copy-file (join-path *harness* (name-harness function)) (join-path source "harness.ves"))
    (copy-file (join-path *shared* "show.ves") (join-path source "show.ves"))
    (write-text (join-path source "kernel.ves") (write-kernel function))
    (write-text (join-path folder "build.ves") (replace-text settings "LinuxX86_64" target))

    (build-project compiler folder)))
