;;;; A Linux program under QEMU, stopped at its first instruction, and all registers that it uses.

(defpackage :user-core
  (:use :cl :ves-base :ves-base/patterns :remote-core)
  (:export #:with-user-core #:call-with-user-core #:read-all-registers
           #:read-user-stack-pointer #:run-to-exit #:list-emulator-words))

(in-package :user-core)

(defstruct processor
  "The emulator of a target with its options, the numbers of two of its registers, and the number of
the system call that ends a program."
  emulator
  options
  program-counter
  stack-pointer
  exit-call)

(defparameter *processors*
  (list (cons "LinuxX86_64"
              (make-processor :emulator "qemu-x86_64" :program-counter 16 :stack-pointer 7
                              :exit-call 231))
        (cons "LinuxThumb"
              (make-processor :emulator "qemu-arm" :program-counter 15 :stack-pointer 13
                              :exit-call 248))
        (cons "LinuxCortexM0"
              (make-processor :emulator "qemu-arm" :options '("-cpu" "cortex-m0")
                              :program-counter 15 :stack-pointer 13 :exit-call 248))
        (cons "LinuxArm64"
              (make-processor :emulator "qemu-aarch64" :program-counter 32 :stack-pointer 31
                              :exit-call 94))
        (cons "LinuxRISCV32"
              (make-processor :emulator "qemu-riscv32" :program-counter 32 :stack-pointer 2
                              :exit-call 94))
        (cons "LinuxRISCV64"
              (make-processor :emulator "qemu-riscv64" :program-counter 32 :stack-pointer 2
                              :exit-call 94))))

(defparameter *system-files* "sys|csr|virtual|tls|pauth"
  "Files with registers of the system, which hold no values of a program.")

(defun find-processor (target)
  (cdr (assoc target *processors* :test #'string=)))

(defun list-emulator-words (target)
  (let ((processor (find-processor target)))
    (cons (processor-emulator processor) (processor-options processor))))

(defun call-with-user-core (function target program words input)
  "Addresses and random bytes are the same in each run, so that two runs can be compared."
  (let* ((processor (find-processor target))
         (port (find-free-port))
         (command (append '("setarch" "-R")
                          (list-emulator-words target)
                          (list "-seed" "1" "-g" (format nil "~d" port) program)
                          words)))
    (with-program (machine command)
      (send-input machine input)
      (close-input machine)

      (with-core (core port (processor-program-counter processor))
        (funcall function core)))))

(defmacro with-user-core ((core target program &key words input) &body body)
  "Binds the core of a program that has its input and has not run yet."
  `(call-with-user-core (lambda (,core) ,@body) ,target ,program ,words ,input))

(defun read-user-stack-pointer (core target)
  (read-register core (processor-stack-pointer (find-processor target))))

(defun run-to-exit (core target)
  "Runs until the program asks the system to end it."
  (run-to-system-call core (processor-exit-call (find-processor target))))

(defun list-register-files (core)
  (loop for (nil file) in (find-matches "href=\"([^\"]+)\"" (read-description core "target.xml"))
        collect file))

(defun number-registers (core)
  "Each file with its registers, as pairs of a name and a number. A register without a number of its
own follows the one before it, over the end of a file too."
  (let ((next-number 0))
    (loop for file in (list-register-files core)
          collect (cons file
                        (loop for (tag name) in (find-matches "<reg name=\"([^\"]+)\"[^>]*>"
                                                              (read-description core file))
                              for own-number = (second (find-match "regnum=\"(\\d+)\"" tag))
                              do (when own-number
                                   (setf next-number (parse-integer own-number)))
                              collect (cons name next-number)
                              do (incf next-number))))))

(defun read-register-if-there (core number)
  (handler-case (read-register core number)
    (core-refusal () nil)))

(defun read-all-registers (core)
  "Pairs of a name and a value for all registers in which a program can leave something."
  (loop for (file . registers) in (number-registers core)
        unless (find-match *system-files* file)
          append (loop for (name . number) in registers
                       collect (cons name (read-register-if-there core number)))))
