;;;; A case is an instruction as GNU as reads it and the Ves value that has to encode it.

(in-package :arm64-encodings)

(defstruct encoding
  text
  value)

(defvar *cases* nil
  "The cases so far, the last first.")

(defun add-case (text value)
  (push (make-encoding :text text :value value) *cases*))

(defun name-register (number is-wide)
  (format nil "~:[w~;x~]~A" is-wide (if (= number 31) "zr" number)))

(defun spell-truth (holds)
  (if holds "true" "false"))

(defun spell-hex (value)
  (format nil "0x~(~X~)" value))

(defun take-low-word (value)
  (ldb (byte 32 0) value))

(defparameter *conditions*
  (split-words "eq ne hs lo mi pl vs vc hi ls ge lt gt le al"))

(defun name-condition (number)
  (nth number *conditions*))

(defparameter *widths* '(nil t))
