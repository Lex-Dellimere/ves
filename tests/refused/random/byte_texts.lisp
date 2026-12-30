;;;; Texts with a character for each byte, so that a file that is no UTF-8 stays as it is.

(defpackage :byte-texts
  (:use :cl)
  (:import-from :ves-base/files #:read-bytes #:write-bytes)
  (:export #:read-byte-text #:write-byte-text))

(in-package :byte-texts)

(defun read-byte-text (path)
  (map 'string #'code-char (read-bytes path)))

(defun write-byte-text (path text)
  (write-bytes path (map '(vector (unsigned-byte 8)) #'char-code text)))
