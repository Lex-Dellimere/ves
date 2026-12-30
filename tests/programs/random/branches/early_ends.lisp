;;;; Random functions that take functions and end early behind and, or, rows and loops.

(defpackage :early-ends
  (:use :cl)
  (:import-from :ves-base/seeded-random #:make-chance)
  (:import-from :early-ends-programs #:draw-program)
  (:export #:*targets* #:write-program))

(in-package :early-ends)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxX86_64" "LinuxRISCV32" "LinuxX86_64" "LinuxArm64"
    "LinuxThumb" "LinuxRISCV64"))

(defun write-program (seed)
  (draw-program (make-chance (format nil "early ends ~d" seed))))
