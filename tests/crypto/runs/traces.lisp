;;;; Follows a program in QEMU: the addresses that it runs through, and one number for all of them.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :questions (merge-pathnames "../questions.lisp" *load-truename*))
(require :targets (merge-pathnames "targets.lisp" *load-truename*))

(defpackage :traces
  (:use :cl :questions :targets)
  (:import-from :ves-base #:run-program #:has-succeeded #:outcome-code #:outcome-output)
  (:export #:+runs-at-once+ #:run-logged #:make-place-reader #:follow-places #:list-places
           #:count-steps #:find-path #:make-mixture #:mix-in #:mixture-number))

(in-package :traces)

(defconstant +runs-at-once+ 3
  "Each run takes a core for QEMU and a part of another one for its trace.")

(defconstant +newline+ 10)
(defconstant +slash+ 47)
(defconstant +odd-factor+ #x9E3779B97F4A7C15)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype word () '(unsigned-byte 64))
(deftype mixture () '(simple-array (unsigned-byte 64) (1)))

(defun run-logged (words input take-piece)
  "Runs QEMU with a log on its error output, which goes to take-piece in bytes as it comes. Gives
what the program printed."
  (let ((outcome (run-program words
                              :input input
                              :form :bytes
                              :take-error-piece take-piece)))
    (unless (has-succeeded outcome)
      (error "~{~A ~}ended with exit code ~A" words (outcome-code outcome)))

    (outcome-output outcome)))

(declaim (inline read-digit))

(defun read-digit (octet)
  "The value of a hexadecimal digit."
  (declare (type (unsigned-byte 8) octet))

  (if (< octet 58)
      (- octet 48)
      (- octet 87)))

(defun make-place-reader (take-place)
  "A function for pieces of a log. The address stands between the first two slashes of a line."
  (declare (type function take-place))

  (let ((slashes 0)
        (place 0))
    (declare (type (unsigned-byte 32) slashes)
             (type (unsigned-byte 60) place))

    (lambda (piece)
      (declare (type octets piece)
               (optimize speed (safety 0)))

      (loop for octet across piece
            do (cond ((= octet +newline+)
                      (setf slashes 0)
                      (setf place 0))
                     ((= octet +slash+)
                      (incf slashes)

                      (when (= slashes 2)
                        (funcall take-place place)))
                     ((= slashes 1)
                      (setf place (logior (ldb (byte 60 0) (ash place 4))
                                          (logand 15 (read-digit octet))))))))))

(defun follow-places (program target question take-place &key is-single)
  "Hands on where each straight piece of code starts, or each instruction if is-single is true."
  (run-logged (append (find-runner target)
                      (when is-single
                        (list "-one-insn-per-tb"))
                      (list "-d" "exec,nochain" program))
              (pack-question question)
              (make-place-reader take-place)))

(defun list-places (program target question)
  "A vector of all addresses."
  (let ((places (make-array 4096 :adjustable t :fill-pointer 0)))
    (follow-places program target question
                   (lambda (place)
                     (vector-push-extend place places)))

    places))

(defun count-steps (program target question)
  "How many instructions a run takes."
  (let ((count 0))
    (declare (type fixnum count))

    (follow-places program target question
                   (lambda (place)
                     (declare (ignore place))

                     (incf count))
                   :is-single t)

    count))

(defun make-mixture ()
  (make-array 1 :element-type 'word :initial-element 0))

(declaim (inline mix-in))

(defun mix-in (mixture number)
  "Each step can be undone, so two rows of numbers that differ in one place never end the same."
  (declare (type mixture mixture)
           (type word number))

  (let ((mixed (ldb (byte 64 0) (* (logxor (aref mixture 0) number) +odd-factor+))))
    (declare (type word mixed))

    (setf (aref mixture 0) (logxor mixed (ash mixed -32)))))

(defun mixture-number (mixture)
  (aref mixture 0))

(defun find-path (program target question)
  "A number for the path. Two runs with the same one go through the same instructions."
  (let ((mixture (make-mixture)))
    (follow-places program target question
                   (lambda (place)
                     (declare (type (unsigned-byte 60) place)
                              (optimize speed (safety 0)))

                     (mix-in mixture place)
                     nil))

    (mixture-number mixture)))

(provide :traces)
