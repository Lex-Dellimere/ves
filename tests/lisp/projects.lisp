;;;; A project of a test: its build.ves, its build and the emulator of its target.

(in-package :ves-tests)

(defparameter *emulators*
  '(("LinuxThumb" "qemu-arm")
    ("LinuxCortexM0" "qemu-arm" "-cpu" "cortex-m0")
    ("LinuxArm64" "qemu-aarch64")
    ("LinuxRISCV32" "qemu-riscv32")
    ("LinuxRISCV64" "qemu-riscv64")))

(defun find-target (build)
  "The target that the text of a build.ves names last, or NIL."
  (let ((matches (find-matches "target = ([A-Za-z0-9_]*)" build)))
    (second (first (last matches)))))

(defun find-emulator (target)
  "The words in front of a program for the target, none for this computer."
  (rest (assoc target *emulators* :test #'equal)))

(defun find-processor-seconds (target)
  "How long a program may calculate. An emulator takes longer, and the library works out f32 and
f64 for a Cortex-M0."
  (cond ((equal target "LinuxCortexM0") 200)
        ((find-emulator target) 80)
        (t 20)))

(defun read-first-words (path)
  "The words of the first line of a file, or none without the file."
  (when (is-file path)
    (split-words (or (first (split-lines (read-text path))) ""))))

(defun is-executable (path)
  (and (is-file path)
       (logtest #o111 (sb-posix:stat-mode (sb-posix:stat path)))))

(defun replace-in-file (path old new)
  (write-text path (replace-text (read-text path) old new)))

(defun build-project (compiler folder &key seconds processor-seconds stack)
  (run-program (list compiler folder)
               :seconds seconds
               :processor-seconds processor-seconds
               :stack stack))
