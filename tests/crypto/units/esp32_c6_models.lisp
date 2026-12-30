;;;; Registers of the ESP32-C6 that Espressif's emulator lacks, from the manual, version 1.2.

(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))
(require :sha-2 (merge-pathnames "../models/sha_2.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :served-units (merge-pathnames "served_units.lisp" *load-truename*))

(defpackage :esp32-c6-models
  (:use :cl :octets :sha-2 :openssl-ciphers :served-units)
  (:export #:make-sha #:make-aes))

(in-package :esp32-c6-models)

(defconstant +remains+ #x5EC2E7
  "What a register holds when a program begins.")

;;; Blocks

(defstruct work
  "polls is how often the unit still answers that it is busy. It stops for ever in the block
stalls-at."
  name (polls 0) stalls-at (blocks 0))

(defun begin-work (name busy-at-first stalls-at)
  (make-work :name name :polls (if busy-at-first 4 0) :stalls-at stalls-at))

(defun has-stalled (work)
  (eql (work-blocks work) (work-stalls-at work)))

(defun is-running (work)
  (plusp (work-polls work)))

(defun poll-work (work)
  "Whether the unit is busy. Each question brings the end of the block nearer."
  (when (is-running work)
    (unless (has-stalled work)
      (decf (work-polls work)))

    t))

(defun begin-block (work)
  (when (is-running work)
    (refuse "~A: a block starts while another runs" (work-name work)))

  (incf (work-blocks work))
  (setf (work-polls work) 3))

(defun keep-still (work place)
  (when (and (is-running work) (not (has-stalled work)))
    (refuse "~A: #x~(~X~) is touched while a block runs" (work-name work) place)))

;;; Registers

(defun fill-registers (words first end word)
  (loop for place from first below end by 4
        do (setf (gethash place words) word)))

(defun read-words (words place size)
  "The bytes of registers that follow each other."
  (join-list (loop for at from place below (+ place size) by 4
                   collect (write-little (gethash at words) 4))))

(defun write-words (words place octets)
  (loop for part in (split-octets octets 4)
        for at from place by 4
        do (setf (gethash at words) (read-little part))))

(defun find-register (work words place)
  (multiple-value-bind (word is-known) (gethash place words)
    (unless is-known
      (refuse-place (work-name work) "reads" place))

    (keep-still work place)

    word))

(defun is-zero (octets)
  (every #'zerop octets))

;;; The SHA accelerator, chapter 23

(defconstant +sha-mode+ #x00)
(defconstant +sha-start+ #x10)
(defconstant +sha-go-on+ #x14)
(defconstant +sha-busy+ #x18)
(defconstant +sha-state+ #x40)
(defconstant +sha-block+ #x80)
(defconstant +mode-of-sha-256+ 2)

(defun make-sha-registers ()
  (let ((words (make-hash-table)))
    (setf (gethash +sha-mode+ words) 1)
    (fill-registers words +sha-state+ (+ +sha-state+ 32) +remains+)
    (fill-registers words +sha-block+ (+ +sha-block+ 64) +remains+)

    words))

(defun hash-block (work words place)
  "A start begins with the first state of SHA-256, and any other block with the state it finds."
  (let ((state (if (= place +sha-start+)
                   (shape-first-state *sha-256*)
                   (mapcar #'read-big (split-octets (read-words words +sha-state+ 32) 4)))))
    (begin-block work)
    (write-words words
                 +sha-state+
                 (join-list (loop for word in (mix-block *sha-256* state
                                                         (read-words words +sha-block+ 64))
                                  collect (write-big word 4))))))

(defun write-sha (work words place word)
  (keep-still work place)

  (cond ((member place (list +sha-start+ +sha-go-on+))
         (let ((mode (gethash +sha-mode+ words)))
           (unless (and (= word 1) (= mode +mode-of-sha-256+))
             (refuse "SHA: #x~(~X~) is written with ~D in mode ~D" place word mode)))

         (hash-block work words place))
        ((nth-value 1 (gethash place words)) (setf (gethash place words) word))
        (t (refuse-place "SHA" "writes" place))))

(defun read-sha (work words place)
  (if (= place +sha-busy+)
      (if (poll-work work) 1 0)
      (find-register work words place)))

(defun make-sha (&key busy-at-first stalls-at)
  "A unit that has stalled keeps what it holds."
  (let ((work (begin-work "SHA" busy-at-first stalls-at))
        (words (make-sha-registers)))
    (make-unit :name "SHA"
               :base #x60089000
               :size #x400
               :read (lambda (place) (read-sha work words place))
               :write (lambda (place word) (write-sha work words place word))
               :is-clear (lambda ()
                           (or stalls-at
                               (and (is-zero (read-words words +sha-state+ 32))
                                    (is-zero (read-words words +sha-block+ 64))))))))

;;; The AES accelerator in its typical mode, section 19.4

(defconstant +aes-key+ #x00)
(defconstant +aes-text+ #x20)
(defconstant +aes-result+ #x30)
(defconstant +aes-mode+ #x40)
(defconstant +aes-start+ #x48)
(defconstant +aes-state+ #x4C)
(defconstant +aes-takes-dma+ #x90)
(defconstant +aes-ends-dma+ #xB8)

(defparameter *key-sizes* '((0 . 16) (2 . 32))
  "The size of the key in each mode that encrypts.")

(defstruct (aes (:constructor join-aes (work words is-after-dma)))
  "After DMA the unit waits in a state of its own until the program ends it."
  work words is-after-dma)

(defun make-aes-registers (after-dma)
  (let ((words (make-hash-table)))
    (fill-registers words 0 +aes-mode+ +remains+)
    (setf (gethash +aes-mode+ words) 6)
    (setf (gethash +aes-takes-dma+ words) (if after-dma 1 0))

    words))

(defun read-aes (aes place)
  (cond ((/= place +aes-state+) (find-register (aes-work aes) (aes-words aes) place))
        ((poll-work (aes-work aes)) 1)
        ((aes-is-after-dma aes) 2)
        (t 0)))

(defun encrypt-text (aes word)
  (let* ((words (aes-words aes))
         (key-size (cdr (assoc (gethash +aes-mode+ words) *key-sizes*))))
    (unless (and key-size
                 (= word 1)
                 (zerop (gethash +aes-takes-dma+ words))
                 (not (aes-is-after-dma aes)))
      (refuse "AES: a block starts in the wrong mode"))

    (begin-block (aes-work aes))
    (write-words words
                 +aes-result+
                 (encrypt-blocks (read-words words +aes-key+ key-size)
                                 (read-words words +aes-text+ 16)))))

(defun is-writable (aes place)
  (and (nth-value 1 (gethash place (aes-words aes)))
       (not (<= +aes-result+ place (+ +aes-result+ 15)))))

(defun write-aes (aes place word)
  (keep-still (aes-work aes) place)

  (cond ((= place +aes-start+) (encrypt-text aes word))
        ((= place +aes-ends-dma+) (setf (aes-is-after-dma aes) nil))
        ((is-writable aes place) (setf (gethash place (aes-words aes)) word))
        (t (refuse-place "AES" "writes" place))))

(defun is-aes-clear (words)
  "No key is left, and the result is that of a block of zeros under a key of zeros."
  (and (is-zero (read-words words +aes-key+ 48))
       (equalp (read-words words +aes-result+ 16)
               (encrypt-blocks (make-octets 16) (make-octets 16)))))

(defun make-aes (&key busy-at-first stalls-at after-dma)
  "A unit that has stalled keeps what it holds."
  (let* ((words (make-aes-registers after-dma))
         (aes (join-aes (begin-work "AES" busy-at-first stalls-at) words after-dma)))
    (make-unit :name "AES"
               :base #x60088000
               :size #x400
               :read (lambda (place) (read-aes aes place))
               :write (lambda (place word) (write-aes aes place word))
               :is-clear (lambda ()
                           (or stalls-at (is-aes-clear words))))))

(provide :esp32-c6-models)
