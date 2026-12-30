;;;; Reads the timing bit of Arm64, PSTATE.DIT, when a program comes to its schedule.

(defpackage :timing-bit
  (:use :cl :ves-base :remote-core :secret-projects :secret-linux)
  (:export #:test-timing-bit))

(in-package :timing-bit)

(defparameter *target* "LinuxArm64")

(defparameter *program-counter* 32)

(defparameter *state-register* 33)

(defparameter *timing-bit* 24)

(defparameter *plain-program* "reactor Main {
    on start {
        Linux::exit(0)
    }
}
")

(defparameter *cases*
  '(("max" "kinds" t) ("cortex-a53" "kinds" nil) ("max" "plain" nil))
  "A processor, a program and whether the bit has to be on. A core that lacks the bit must run the
program as well, and a program without a secret must leave the bit alone.")

(defun build-program (compiler folder name)
  (let ((built (if (string= name "plain")
                   (build-source compiler folder *target* *plain-program*)
                   (build-source-file compiler
                                      folder
                                      *target*
                                      (join-path "programs" name "src" "main.ves")))))
    (or (built-program built)
        (error "~a does not build: ~a" name (cut-text (built-messages built) 200)))))

(defun read-timing-bit (program processor)
  "Whether the bit is on at the first instruction of the schedule."
  (let ((port (find-free-port)))
    (with-program (machine (list "qemu-aarch64" "-cpu" processor "-g" (format nil "~d" port)
                                 program "1"))
      (close-input machine)

      (with-core (core port *program-counter*)
        (run-to core (find-function program "schedule"))
        (logbitp *timing-bit* (read-register core *state-register*))))))

(defun judge-case (compiler folder processor name is-wanted)
  (let ((is-on (read-timing-bit (build-program compiler folder name) processor)))
    (unless (eq is-on is-wanted)
      (format nil "the bit is ~:[off~;on~] for ~a on ~a" is-on name processor))))

(defun test-timing-bit (compiler)
  (collect-complaints (lambda (folder item) (apply #'judge-case compiler folder item))
                      *cases*))
