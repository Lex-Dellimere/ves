;;;; The target and the tools that go with it, from TARGET and WITH.

(in-package :ves-archives)

(defparameter *target* (environment-text "TARGET" "LinuxX86_64"))

(defun is-small ()
  (string= *target* "LinuxCortexM0"))

(defun is-arm ()
  (or (string= *target* "LinuxThumb") (is-small)))

(defparameter *processor*
  (if (is-small) "cortex-m0" "cortex-m4"))

(defparameter *tools*
  (if (is-arm) "arm-none-eabi-" ""))

(defparameter *core*
  (if (is-arm)
      (list (format nil "-mcpu=~A" *processor*) "-mthumb")
      '()))

(defparameter *whole*
  (if (is-arm)
      '("--specs=rdimon.specs" "-Wl,--section-start=.init=0x20000")
      '("-no-pie")))

(defparameter *runner*
  (if (is-arm)
      (list "qemu-arm" "-cpu" *processor*)
      '()))

(defparameter *compiler*
  (cond ((string/= (environment-text "WITH" "") "clang")
         (list (format nil "~Agcc" *tools*)))
        ((is-small) '("clang" "--target=thumbv6m-none-eabi"))
        ((is-arm) '("clang" "--target=thumbv7em-none-eabi"))
        (t '("clang"))))

(defparameter *plain* '("-O2" "-ffreestanding" "-fno-pic"))

(defun name-tool (name)
  (format nil "~A~A" *tools* name))

(defun list-runner-words (program)
  "The words that run a program of the target for at most 20 s."
  (append '("timeout" "20") *runner* (list program)))
