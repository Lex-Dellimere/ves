;;;; Tests the drivers of the ESP32-C6 and the RP2350 in their emulators.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :scripts (merge-pathnames "runs/scripts.lisp" *load-truename*))

(defpackage :chips
  (:use :cl :scripts)
  (:import-from :ves-base #:run-driver #:count-default-jobs))

(in-package :chips)

(defparameter *scripts*
  '(("units/emulated") ("units/modelled") ("units/leftovers") ("units/paths")
    ("units/rp2350_sha") ("units/rp2350_noise")))

(defun main ()
  (run-scripts *scripts* :jobs (count-default-jobs)))

(run-driver #'main
            :about "Tests the drivers of the ESP32-C6 and the RP2350 in their emulators.")
