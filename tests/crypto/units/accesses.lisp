;;;; Loads and stores of one register on RISC-V, read from the bytes of an instruction.

(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))

(defpackage :accesses
  (:use :cl :octets)
  (:export #:access-is-load #:access-size #:access-register #:access-address #:access-length
           #:read-access))

(in-package :accesses)

(defconstant +load+ #x03)
(defconstant +store+ #x23)

(defstruct access
  "size counts the bytes that move, and length those of the instruction."
  is-load size register address length)

(defun read-signed (number bits)
  (if (logbitp (1- bits) number)
      (- number (ash 1 bits))
      number))

(defun find-address (registers base distance)
  (ldb (byte 32 0) (+ (elt registers base) distance)))

(defun read-long-load (word registers)
  "Loads that keep the sign are left out, since a word of a unit has none."
  (let ((size (ash 1 (ldb (byte 2 12) word))))
    (when (and (<= size 4)
               (or (= size 4) (logbitp 14 word)))
      (make-access :is-load t
                   :size size
                   :register (ldb (byte 5 7) word)
                   :address (find-address registers
                                          (ldb (byte 5 15) word)
                                          (read-signed (ldb (byte 12 20) word) 12))
                   :length 4))))

(defun read-long-store (word registers)
  (let ((distance (logior (ash (ldb (byte 7 25) word) 5)
                          (ldb (byte 5 7) word))))
    (when (< (ldb (byte 3 12) word) 3)
      (make-access :is-load nil
                   :size (ash 1 (ldb (byte 2 12) word))
                   :register (ldb (byte 5 20) word)
                   :address (find-address registers
                                          (ldb (byte 5 15) word)
                                          (read-signed distance 12))
                   :length 4))))

(defun read-short-access (half registers)
  "The forms of two bytes, which move a word and name the registers from 8 to 15."
  (let ((distance (logior (ash (ldb (byte 3 10) half) 3)
                          (ash (ldb (byte 1 6) half) 2)
                          (ash (ldb (byte 1 5) half) 6)))
        (kind (ldb (byte 3 13) half)))
    (when (and (zerop (ldb (byte 2 0) half))
               (member kind '(#b010 #b110)))
      (make-access :is-load (= kind #b010)
                   :size 4
                   :register (+ 8 (ldb (byte 3 2) half))
                   :address (find-address registers (+ 8 (ldb (byte 3 7) half)) distance)
                   :length 2))))

(defun read-access (code registers)
  "The load or store in four bytes of code, or nil for any other instruction."
  (let ((word (read-little code)))
    (cond ((/= (ldb (byte 2 0) word) 3) (read-short-access (ldb (byte 16 0) word) registers))
          ((= (ldb (byte 7 0) word) +load+) (read-long-load word registers))
          ((= (ldb (byte 7 0) word) +store+) (read-long-store word registers)))))

(provide :accesses)
