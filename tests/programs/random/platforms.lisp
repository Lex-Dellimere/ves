;;;; Where random programs run: as programs of Linux on six targets, or on two boards of QEMU.

(defpackage :random-platforms
  (:use :cl :ves-base)
  (:export #:platform-name #:platform-regions #:platform-place #:platform-exit-call
           #:platform-runner #:platform-logs-to-output
           #:*linux-names* #:find-linux-platform #:find-watched-board #:build-watcher))

(in-package :random-platforms)

(defstruct platform
  "The place is the line of the project that names it. The runner stands before the path of the
program. A board logs to the output of QEMU, Linux to the error output."
  name
  place
  (regions "")
  (exit-call "Linux::exit(0)")
  runner
  logs-to-output)

(defparameter *linux-runners*
  '(("LinuxX86_64")
    ("LinuxThumb" "qemu-arm")
    ("LinuxCortexM0" "qemu-arm" "-cpu" "cortex-m0")
    ("LinuxArm64" "qemu-aarch64")
    ("LinuxRISCV32" "qemu-riscv32")
    ("LinuxRISCV64" "qemu-riscv64")))

(defparameter *linux-names* (mapcar #'first *linux-runners*))

(defparameter *board-regions* "flash: Region = Region { start = 0x8000_0000, size = 8MiB }
sram: Region = Region { start = 0x8080_0000, size = 8MiB }

")

(defparameter *watcher-source* (join-path (this-folder) "lined_up.c"))

(defun find-linux-platform (name)
  (make-platform :name name
                 :place (format nil "target = ~a," name)
                 :runner (rest (assoc name *linux-runners* :test #'string=))))

(defun build-watcher (folder)
  "Builds the plugin that ends a run at the first load or store that is not lined up."
  (let* ((path (join-path folder "lined_up.so"))
         (outcome (run-program (list "cc" "-O2" "-shared" "-fPIC" "-o" path *watcher-source*))))
    (unless (has-succeeded outcome)
      (error "cc does not build the plugin: ~a" (outcome-errors outcome)))

    path))

(defun find-watched-board (bits watcher)
  "The board of QEMU with 32 or 64 bits, watched by the plugin."
  (let ((name (if (= bits 32) "QemuVirt" "QemuVirt64")))
    (make-platform :name name
                   :place (format nil "board = ~a,~%    regions = [flash, sram]," name)
                   :regions *board-regions*
                   :exit-call "Bare::exit(0)"
                   :runner (list (format nil "qemu-system-riscv~d" bits)
                                 "-M" "virt" "-m" "256" "-bios" "none" "-display" "none"
                                 "-monitor" "none" "-serial" "stdio" "-plugin" watcher "-kernel")
                   :logs-to-output t)))
