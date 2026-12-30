;;;; The kinds of readings: how one is made from noise, rounded and stored.

(defpackage :reading-kinds
  (:use :cl :ves-expected)
  (:export #:count-steps #:make-reading #:round-to-kind #:read-raw #:list-kinds))

(in-package :reading-kinds)

(defconstant step-limit (ash 1 48))

(defun count-steps (value)
  "The value in steps of 1/65536."
  (limit-value (round (* value 65536)) (- step-limit) step-limit))

(defstruct kind
  make
  round
  raw)

(defun make-reading (kind noise)
  (funcall (kind-make kind) noise))

(defun round-to-kind (kind value)
  (funcall (kind-round kind) value))

(defun read-raw (kind value)
  (funcall (kind-raw kind) value))

(defun make-whole-kind (bits low high &optional (scale 1))
  (make-kind :make (lambda (noise)
                     (/ (if (minusp low) (read-signed noise bits) noise) scale))
             :round (lambda (value)
                      (/ (limit-value (round (* value scale)) low high) scale))
             :raw (lambda (value)
                    (values (truncate (* value scale))))))

(defun make-part-kind (bits low high scale)
  (let ((whole (make-whole-kind bits low high scale)))
    (make-kind :make (kind-make whole)
               :round (kind-round whole)
               :raw (lambda (value)
                      (logand (read-raw whole value) #xFFFF)))))

(defun make-float-reading (noise)
  (let ((size (make-single (read-signed noise 32)))
        (factor (nth (mod noise 3) (list (make-single 0.00001d0) 1 (make-single 1d25)))))
    (make-single (* size factor))))

(defun make-float-kind ()
  (make-kind :make #'make-float-reading
             :round #'make-single
             :raw #'read-single-bits))

(defun list-kinds ()
  (list (make-whole-kind 16 (- (ash 1 15)) (1- (ash 1 15)))
        (make-whole-kind 32 (- (ash 1 31)) (1- (ash 1 31)))
        (make-whole-kind 32 0 (1- (ash 1 32)))
        (make-whole-kind 32 (- (ash 1 31)) (1- (ash 1 31)) 65536)
        (make-part-kind 16 (- (ash 1 15)) (1- (ash 1 15)) 32768)
        (make-float-kind)))
