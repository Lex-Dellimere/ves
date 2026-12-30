;;;; Runs a program without a board on the plain machine.

(defpackage :plain-run
  (:use :cl :octets :core-state :core-run :elf-image :plain-machine :options)
  (:export #:ending #:ending-printed #:ending-logged #:ending-reason
           #:run-linux-program #:run-bare-program #:run-plain))

(in-package :plain-run)

(defparameter *usage*
  "run_plain.lisp PROGRAM [--linux] [--v7] [--steps N]

PROGRAM is an ELF file for a bare Cortex-M core, or with --linux for Linux on ARM. The core is an
M33, and with --v7 an M4. The run ends after N instructions, 30000000 when none are given. Prints
what the program printed, and why it ended.")

(defconstant +most-steps+ 30000000)

(defstruct ending
  "What a program printed on its two ways out, and why it ended."
  (printed "" :type string)
  (logged "" :type string)
  (reason "" :type string))

(defun find-reason (machine steps)
  (handler-case (progn
                  (run-core (machine-core machine) steps)
                  "it runs on")
    (run-stopped (stop)
      (stop-reason stop))))

(defun is-exit (reason)
  (and (>= (length reason) 4)
       (string= "exit" reason :end2 4)))

(defun describe-reason (machine reason)
  (if (is-exit reason)
      reason
      (format nil "~A, at ~A"
              reason
              (name-address (machine-image machine) (register (machine-core machine) 15)))))

(defun run-machine (machine steps)
  (let ((reason (find-reason machine steps)))
    (make-ending :reason (describe-reason machine reason)
                 :printed (decode-text (machine-printed machine))
                 :logged (decode-text (machine-logged machine)))))

(defun run-linux-program (path is-v8 steps)
  (run-machine (make-linux-machine path is-v8) steps))

(defun run-bare-program (path is-v8 steps)
  (run-machine (make-bare-machine path is-v8) steps))

(defparameter *options*
  '(("--linux" . nil)
    ("--v7" . nil)
    ("--steps" . read-integer)))

(defun run-plain (words stream)
  (multiple-value-bind (options programs) (read-options words *options*)
    (unless (= (length programs) 1)
      (error 'usage-error :text *usage*))

    (let ((ending (funcall (if (find-option options "--linux")
                               #'run-linux-program
                               #'run-bare-program)
                           (first programs)
                           (not (find-option options "--v7"))
                           (find-option options "--steps" +most-steps+))))
      (write-string (ending-logged ending) *error-output*)
      (format stream "~A~A~%" (ending-printed ending) (ending-reason ending))
      0)))
