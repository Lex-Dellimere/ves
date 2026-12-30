;;;; Follows keys through the finished machine code for RISC-V: no time may depend on them.

(defpackage :secret-paths
  (:use :cl :ves-base :ves-base/seeded-random :secret-linux :secret-projects :riscv-machine)
  (:export #:test-secret-paths #:test-found-leaks))

(in-package :secret-paths)

(defparameter *source* "programs/choices/src/main.ves")

(defparameter *key-count* 4)

(defparameter *key-size* 64)

(defparameter *followed-targets* '("LinuxRISCV32" "LinuxRISCV64"))

(defparameter *leaks* '(("branch.ves" . "a branch")
                        ("address.ves" . "a load address")
                        ("division.ves" . "a division"))
  "Programs whose time depends on their input, with the first place where it does.")

(defun build-followed (compiler folder target source)
  (let ((built (build-source-file compiler (join-path folder target) target source)))
    (or (built-program built)
        (error "~a does not build for ~a: ~a"
               source target (cut-text (built-messages built) 400)))))

(defun draw-key (number)
  (draw-bytes (make-chance number) *key-size*))

(defun list-written-bytes (program key)
  "What the program writes on this machine."
  (outcome-output (run-program (list program) :input key :form :bytes :seconds 20)))

(defun judge-key (host-program program key)
  (handler-case
      (let ((run (follow-input (read-bytes program) key)))
        (unless (equalp (run-written run) (list-written-bytes host-program key))
          "it gives another answer than on x86-64"))
    (leak (leak)
      (format nil "~a, in ~a" leak (find-function-at program (leak-place leak))))))

(defun judge-target (compiler folder target)
  (let ((host-program (build-followed compiler folder "LinuxX86_64" *source*))
        (program (build-followed compiler folder target *source*)))
    (loop for number below *key-count*
          for complaint = (judge-key host-program program (draw-key number))
          when complaint
            return (format nil "~a, key ~d: ~a" target number complaint))))

(defun test-secret-paths (compiler)
  (collect-complaints (lambda (folder target) (judge-target compiler folder target))
                      *followed-targets*))

(defun judge-leak (compiler folder target name place)
  "The follower has to stop at a leak that is there."
  (let ((program (build-followed compiler folder target (join-path "leaks" name))))
    (handler-case
        (progn
          (follow-input (read-bytes program) (draw-key 0))
          (format nil "~a runs to its end on ~a" name target))
      (leak (leak)
        (unless (starts-with place (format nil "~a" leak))
          (format nil "~a on ~a: ~a" name target leak))))))

(defun test-found-leaks (compiler)
  (collect-complaints (lambda (folder item)
                        (destructuring-bind (target name . place) item
                          (judge-leak compiler folder target name place)))
                      (loop for target in *followed-targets*
                            append (loop for leak in *leaks*
                                         collect (cons target leak)))))
