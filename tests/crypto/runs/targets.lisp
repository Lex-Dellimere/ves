;;;; The processors of the test programs, and what runs the programs of each.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :targets
  (:use :cl)
  (:import-from :ves-base #:environment-text #:join-path #:split-text)
  (:export #:*all-targets* #:choose-targets #:find-runner #:find-short-name))

(in-package :targets)

(defparameter *home* (sb-ext:native-namestring (user-homedir-pathname)))

(defparameter *runners*
  `(("LinuxX86_64")
    ("LinuxThumb" "qemu-arm")
    ("LinuxRISCV32" ,(join-path *home* ".local/opt/qemu-user/bin/qemu-riscv32"))
    ("LinuxRISCV64" "qemu-riscv64")
    ("LinuxArm64" "qemu-aarch64")))

(defparameter *all-targets* (mapcar #'first *runners*))

(defun choose-targets (known &optional (usual known))
  "Those in the variable TARGETS, which stand between commas, or else the usual ones."
  (let ((named (environment-text "TARGETS")))
    (if named
        (loop for target in (split-text named ",")
              unless (member target known :test #'string=)
                do (error "this check knows no target ~A, only~{ ~A~}" target known)
              collect target)
        usual)))

(defun find-runner (target)
  "The words in front of a program, none for this computer itself."
  (rest (assoc target *runners* :test #'string=)))

(defun find-short-name (target)
  "The processor without the system."
  (subseq target (length "Linux")))

(provide :targets)
