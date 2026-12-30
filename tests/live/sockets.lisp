;;;; Sockets that another program opens by their path.

(defpackage :sockets
  (:use :cl :ves-base :checks)
  (:export #:await-socket))

(in-package :sockets)

(defconstant +longest-path+ 107 "The bytes that Linux takes as the path of a socket.")

(defun is-socket (path)
  (handler-case (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:stat path)))
    (sb-posix:syscall-error () nil)))

(defun await-socket (path)
  "It is a fault when nobody opens it in time."
  (check-that (format nil "~A is short enough for a socket" path)
              (<= (length (encode-text path)) +longest-path+))
  (check-that (format nil "somebody listens at ~A" path)
              (await (lambda () (is-socket path)) :seconds 30)))
