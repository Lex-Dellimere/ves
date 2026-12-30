;;;; What a fault says and where it happened.

(defpackage :ves-base/faults
  (:use :cl :ves-base/texts)
  (:export #:fault #:fault-p #:fault-message #:fault-frames #:describe-fault #:note-fault
           #:call-with-faults))

(in-package :ves-base/faults)

;; With --script an exhausted stack or memory would end SBCL at once, and here it is a fault.
(setf (sb-alien:extern-alien "lose_on_corruption_p" sb-alien:int) 0)

(defconstant most-frames 6)
(defconstant most-width 60)

(defstruct fault
  "A condition as text, with a line for each function of the driver at work, the innermost first."
  message
  frames)

(defun find-function-name (name)
  "The name of the function in a frame. An inner function goes by the name of its outer one."
  (typecase name
    (symbol name)
    (cons (let ((outer (member :in name)))
            (find-function-name (if outer (second outer) (second name)))))))

(defun find-owner (frame)
  (let ((name (find-function-name (first frame))))
    (and name (symbol-package name))))

(defun is-of-the-driver (frame)
  "Whether the function is neither one of the system nor one of the base."
  (let ((owner (find-owner frame)))
    (and owner
         (notany (lambda (start)
                   (starts-with start (package-name owner)))
                 '("COMMON-LISP" "SB-" "VES-BASE/" "VES-LOADER" "VES-COMPILER")))))

(defun print-argument (argument)
  (let ((*print-length* 4)
        (*print-level* 2)
        (*print-pretty* nil))
    (typecase argument
      (string (prin1-to-string (cut-text argument most-width)))
      ((or number symbol character cons) (cut-text (prin1-to-string argument) most-width))
      (sb-debug::unprintable-object "?")
      (t (format nil "#<~(~A~)>" (let ((type (type-of argument)))
                                   (if (consp type) (first type) type)))))))

(defun print-frame (frame)
  (format nil "~(~A~)~{ ~A~}"
          (find-function-name (first frame))
          (mapcar #'print-argument (rest frame))))

(defun list-frames ()
  (let ((frames (remove-if-not #'is-of-the-driver
                               (sb-debug:list-backtrace :count 1000 :from :current-frame))))
    (mapcar #'print-frame (subseq frames 0 (min most-frames (length frames))))))

(defun note-fault (condition)
  (make-fault :message (or (ignore-errors (princ-to-string condition))
                           (prin1-to-string (type-of condition)))
              :frames (list-frames)))

(defun call-with-faults (function)
  "The values of the function, or a fault when it ends with one."
  (block call
    (handler-bind ((serious-condition (lambda (condition)
                                        (return-from call (note-fault condition)))))
      (funcall function))))

(defun describe-fault (fault)
  "The message and then the frames, each on a line."
  (format nil "~A~{~%    in ~A~}" (fault-message fault) (fault-frames fault)))
