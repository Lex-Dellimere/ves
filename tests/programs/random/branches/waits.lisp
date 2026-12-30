;;;; Random waits behind rows, in loops and in functions that end early. Some change what they test.

(defpackage :waits
  (:use :cl)
  (:import-from :ves-base/seeded-random #:make-chance)
  (:import-from :early-ends-programs #:draw-program)
  (:export #:*targets* #:write-program))

(in-package :waits)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxX86_64" "LinuxRISCV32" "LinuxX86_64" "LinuxArm64"
    "LinuxThumb" "LinuxRISCV64"))

(defun write-program (seed)
  (draw-program (make-chance (format nil "waits ~d" seed)) :has-waits t))
