;;;; The functions that functions.txt lists.
(defpackage :math-functions
  (:use :cl :ves-base)
  (:export #:function-bits #:function-domain #:function-module #:function-name #:function-part
           #:function-width #:is-power #:list-functions #:select-functions))

(in-package :math-functions)

(defparameter *list* (join-path (this-folder) "functions.txt"))

(defstruct (math-function (:conc-name function-))
  "NAME is that of the oracle, BITS is 32, 64, pair, power32 or power64, PART is the function of
MODULE and DOMAIN the ranges of its input. No range stands for every input."
  name
  bits
  module
  part
  domain)

(defun is-power (function)
  (starts-with "power" (function-bits function)))

(defun function-width (function)
  "The bits of the result, 32 or 64, as text."
  (let ((bits (function-bits function)))
    (cond ((is-power function) (subseq bits (length "power")))
          ((string= bits "pair") "32")
          (t bits))))

(defun read-function (line)
  (destructuring-bind (name bits module part &rest domain) (split-words line)
    (make-math-function :name name :bits bits :module module :part part :domain domain)))

(defun list-functions ()
  (loop for line in (split-lines (read-text *list*))
        unless (or (starts-with "#" line) (null (split-words line)))
          collect (read-function line)))

(defun select-functions (words width)
  "Those whose name in the oracle or in the library is among the words, or all if there are none. A
WIDTH other than NIL leaves the functions of the other one out."
  (flet ((is-wanted (function)
           (and (or (null words)
                    (member (function-name function) words :test #'string=)
                    (member (function-part function) words :test #'string=))
                (or (null width) (string= (function-width function) width)))))
    (remove-if-not #'is-wanted (list-functions))))
