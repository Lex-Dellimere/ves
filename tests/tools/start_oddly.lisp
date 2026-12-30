;;;; Becomes a program that starts without something it usually has:
;;;; start_oddly.lisp WAY... -- PROGRAM WORD...
;;;; The ways are no-children (it ignores SIGCHLD), no-reader (nobody reads its output),
;;;; small-stack (1 MB, and it may not ask for more), small-space (2 GB of addresses) and
;;;; no-handle-0 to no-handle-2.

(require "sb-posix")

(defpackage :start-oddly
  (:use :cl :sb-alien))

(in-package :start-oddly)

(defconstant +use-default+ 0)
(defconstant +ignore+ 1)

(defun set-signal (number way)
  (alien-funcall (extern-alien "signal" (function unsigned-long int unsigned-long)) number way))

(defun lose-reader ()
  (multiple-value-bind (reading writing) (sb-posix:pipe)
    (sb-posix:close reading)
    (sb-posix:dup2 writing 1)
    (sb-posix:close writing))

  (set-signal sb-posix:sigpipe +use-default+))

(defconstant +stack-limit+ 3)
(defconstant +address-limit+ 9)

(defun set-limit (limit bytes)
  (with-alien ((limits (array unsigned-long 2)))
    (setf (deref limits 0) bytes
          (deref limits 1) bytes)

    (alien-funcall (extern-alien "setrlimit" (function int int (* (array unsigned-long 2))))
                   limit
                   (addr limits))))

(defun prepare (way)
  (cond ((string= way "no-children") (set-signal sb-posix:sigchld +ignore+))
        ((string= way "no-reader") (lose-reader))
        ((string= way "small-stack") (set-limit +stack-limit+ (* 1024 1024)))
        ((string= way "small-space") (set-limit +address-limit+ (* 2 1024 1024 1024)))
        ((string= way "no-handle-0") (sb-posix:close 0))
        ((string= way "no-handle-1") (sb-posix:close 1))
        ((string= way "no-handle-2") (sb-posix:close 2))
        (t (error "there is no way ~A" way))))

(defun become (words)
  "Comes back only when the program can't start."
  (let ((list (make-alien c-string (1+ (length words)))))
    (loop for word in words
          for index from 0
          do (setf (deref list index) word))

    (setf (deref list (length words)) nil)

    (alien-funcall (extern-alien "execvp" (function int c-string (* c-string)))
                   (first words)
                   list)))

(let* ((words (rest sb-ext:*posix-argv*))
       (divide (position "--" words :test #'string=)))
  (mapc #'prepare (subseq words 0 divide))
  (become (subseq words (1+ divide)))
  (sb-ext:exit :code 127 :abort t))
