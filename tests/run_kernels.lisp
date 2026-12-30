;;;; Types commands into examples/kernel on x86-64 and RISC-V in QEMU, also with a start from UEFI.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-kernels
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-kernels)

(defparameter *firmware*
  '("/usr/share/OVMF/OVMF_CODE_4M.fd" "/usr/share/OVMF/OVMF_VARS_4M.fd"))

(defstruct machine
  "A board, the texts of build.ves that change for it, and what stands in front of the program."
  name
  changes
  words
  starts-from-firmware)

(defun list-pc-words ()
  (list "qemu-system-x86_64" "-M" "q35" "-cpu" "max" "-net" "none" "-display" "none"
        "-monitor" "none" "-serial" "stdio" "-device" "isa-debug-exit,iobase=0xf4,iosize=4"))

(defun list-virt-words (bits)
  (list (format nil "qemu-system-riscv~D" bits) "-M" "virt" "-bios" "none" "-display" "none"
        "-monitor" "none" "-serial" "stdio" "-kernel"))

(defun list-virt-changes (board)
  (list (list "QemuPC" board)
        '("start = 0x0200_0000" "start = 0x8000_0000")
        '("start = 0x0240_0000" "start = 0x8040_0000")))

(defparameter *machines*
  (list (make-machine :name "x86_64" :words (append (list-pc-words) (list "-kernel")))
        (make-machine :name "x86_64_from_uefi" :words (list-pc-words) :starts-from-firmware t)
        (make-machine :name "riscv64"
                      :changes (list-virt-changes "QemuVirt64")
                      :words (list-virt-words 64))
        (make-machine :name "riscv32"
                      :changes (list-virt-changes "QemuVirt")
                      :words (list-virt-words 32))))

(defparameter *typed*
  (format nil "~{~A~C~}"
          (loop for command in '("help" "memory" "time" "fault" "nonsense" "time" "off")
                append (list command #\Return))))

(defparameter *wanted*
  '("help, memory, time, fault, off"
    "[1-9][0-9]* MiB of memory are free"
    "up for [0-9]+ s"
    "stores into the page that is not there"
    "the core stopped at 0x[0-9a-f]{8}"
    "console ready, type help"
    "no such command, type help"
    "up for [0-9]+ s"))

(defun make-disk (folder)
  "A folder that QEMU shows to the firmware as a disk with the program on it."
  (let ((boot (join-path folder "disk/EFI/BOOT")))
    (make-folder boot)
    (copy-file (join-path folder "build/program.efi") (join-path boot "BOOTX64.EFI"))

    (join-path folder "disk")))

(defun list-firmware-words (folder)
  (destructuring-bind (code values) *firmware*
    (list "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" code)
          "-drive" (format nil "if=pflash,format=raw,snapshot=on,file=~A" values)
          "-drive" (format nil "format=raw,file=fat:rw:~A" (make-disk folder)))))

(defun list-machine-words (machine folder)
  (append (machine-words machine)
          (if (machine-starts-from-firmware machine)
              (list-firmware-words folder)
              (list (join-path folder "build/program")))))

(defun wait-for-console (program)
  "All that came up to the first line of the console, or up to the end of the time."
  (loop with printed = ""
        for piece = (read-output-piece program :seconds 20)
        while (and piece (plusp (length piece)))
        do (setf printed (concatenate 'string printed (map 'string #'code-char piece)))
        until (contains "type help" printed)
        finally (return printed)))

(defun type-commands (words)
  "The outcome, and what the kernel printed after its first line."
  (with-program (program words :seconds 40)
    (wait-for-console program)
    (send-input program *typed*)

    (let ((outcome (finish-program program)))
      (values outcome (remove #\Return (outcome-output outcome))))))

(defun find-difference (printed)
  "The first line that is not as wanted, or NIL."
  (loop with lines = (remove "" (split-lines printed) :test #'string=)
        for pattern in *wanted*
        for line = (pop lines)
        unless (and line (find-match (format nil "^~A$" pattern) line))
          return (format nil "wanted ~A, got ~A" pattern (or line "the end"))
        finally (return (when lines
                          (format nil "goes on with ~A" (first lines))))))

(defun change-build (machine folder)
  (loop for (old new) in (machine-changes machine)
        do (replace-in-file (join-path folder "build.ves") old new)))

(defun check-machine (machine compiler work)
  (let ((folder (join-path work (machine-name machine))))
    (copy-folder (project-path "examples/kernel") folder)
    (change-build machine folder)

    (let ((built (build-project compiler folder :seconds 60)))
      (if (has-succeeded built)
          (multiple-value-bind (outcome printed) (type-commands (list-machine-words machine folder))
            (or (find-difference printed)
                (unless (has-succeeded outcome)
                  (format nil "ends with ~A" (find-shell-code outcome)))))
          (format nil "does not build: ~A" (join-first-lines (outcome-errors built) 3))))))

(defun main ()
  (with-work-folder (work)
    (let ((compiler (find-compiler)))
      (report-tally (check-all (lambda (machine) (check-machine machine compiler work))
                               *machines*
                               :name #'machine-name
                               :jobs 2)
                    "kernels answer"))))

(run-driver #'main :about "Types commands into examples/kernel on each processor.")
