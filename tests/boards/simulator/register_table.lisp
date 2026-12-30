;;;; The registers of the RP2350 and their bits, from the vendor's list in rp2350_registers.txt.

(defpackage :register-table
  (:use :cl :words)
  (:export #:layout #:layout-name #:layout-reset #:layout-plain #:layout-written #:layout-clears
           #:device #:device-key #:device-name #:device-start #:device-has-aliases
           #:make-devices #:find-layout #:held-word #:reset-registers))

(in-package :register-table)

(defstruct layout
  "Plain bits can be written and read, and written bits only written. Writing 1 to a bit of clears
makes it 0."
  (name "" :type string)
  (reset 0 :type word)
  (plain 0 :type word)
  (written 0 :type word)
  (clears 0 :type word))

(defstruct device
  "Layouts and held have a place for each word. A place without a layout has no register."
  (key :none :type keyword)
  (name "" :type string)
  (start 0 :type word)
  (has-aliases nil :type boolean)
  (layouts (vector) :type simple-vector)
  (held (make-array 0 :element-type 'word) :type (simple-array word (*))))

;;; The list. A line that starts with P begins a device, one with = takes the registers of another
;;; device, and every other line is a register.

(defun split-words (line)
  (remove "" (uiop:split-string line) :test #'string=))

(defun read-hex (text)
  (parse-integer text :radix 16))

(defun make-key (name)
  (intern (substitute #\- #\_ name) :keyword))

(defun begin-device (name start size aliases)
  (make-device :key (make-key name)
               :name name
               :start (read-hex start)
               :has-aliases (string= aliases "1")
               :layouts (make-array (ceiling (read-hex size) 4) :initial-element nil)))

(defun read-layout (name reset plain read written clears taken)
  (declare (ignore read taken))
  (make-layout :name name
               :reset (read-hex reset)
               :plain (read-hex plain)
               :written (read-hex written)
               :clears (read-hex clears)))

(defun add-layout (device offset fields)
  (setf (svref (device-layouts device) (ash (read-hex offset) -2))
        (apply #'read-layout fields)))

(defun take-layouts (device devices name)
  (let ((other (find name devices :key #'device-name :test #'string=)))
    (setf (device-layouts device) (device-layouts other))))

(defun read-table (path)
  (let ((devices '()))
    (dolist (line (uiop:read-file-lines path) (nreverse devices))
      (destructuring-bind (kind . fields) (split-words line)
        (cond ((char= (char kind 0) #\#) nil)
              ((string= kind "P") (push (apply #'begin-device fields) devices))
              ((string= kind "=") (take-layouts (first devices) devices (first fields)))
              (t (add-layout (first devices) kind fields)))))))

(defparameter *list*
  (merge-pathnames "rp2350_registers.txt" #.(or *compile-file-truename* *load-truename*)))

(defvar *table* nil)

(defun find-table ()
  (or *table*
      (setf *table* (read-table *list*))))

;;; Devices with their values

(declaim (inline find-layout held-word (setf held-word)))

(defun find-layout (device offset)
  "The layout of the register at an offset, or NIL."
  (declare (type (unsigned-byte 32) offset))

  (let ((place (ash offset -2))
        (layouts (device-layouts device)))
    (and (< place (length layouts))
         (svref layouts place))))

(defun held-word (device offset)
  (declare (type (unsigned-byte 32) offset))
  (aref (device-held device) (ash offset -2)))

(defun (setf held-word) (value device offset)
  (declare (type (unsigned-byte 32) offset))
  (setf (aref (device-held device) (ash offset -2)) value))

(defun reset-registers (device)
  (loop for layout across (device-layouts device)
        for place from 0
        do (setf (aref (device-held device) place)
                 (if layout (layout-reset layout) 0))))

(defun start-device (device)
  "A device of its own with the layouts of a listed one."
  (let* ((size (length (device-layouts device)))
         (started (copy-device device)))
    (setf (device-held started) (make-array size :element-type 'word :initial-element 0))
    (reset-registers started)
    started))

(defun make-devices ()
  "Each device of the chip with its values after a reset."
  (mapcar #'start-device (find-table)))
