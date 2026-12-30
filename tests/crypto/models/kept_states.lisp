;;;; What hashes hold in memory on the way, as a little-endian processor keeps it.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :keccak (merge-pathnames "keccak.lisp" *load-truename*))
(require :sha-2 (merge-pathnames "sha_2.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "openssl_digests.lisp" *load-truename*))

(defpackage :kept-states
  (:use :cl :octets)
  (:export #:keep-words #:make-sha-512-parts #:make-sponge-parts #:find-parts))

(in-package :kept-states)

(defun keep-words (words &optional (size 8))
  (join-list (map 'list (lambda (word) (write-little word size)) words)))

(defun pick-bits (lane first)
  "Every second bit of a lane, side by side."
  (loop for place below 32
        sum (ash (ldb (byte 1 (+ first (* 2 place))) lane) place)))

(defun part-lane (lane)
  "A lane as processors of 32 bits hold it, with its even bits low and its odd bits high."
  (logior (ash (pick-bits lane 1) 32) (pick-bits lane 0)))

(defun check-digest (message state)
  (let ((made (join-list (loop for word in state
                               collect (write-big word 8)))))
    (assert (equalp made (openssl-digests:compute-digest "SHA512" message)))))

(defun make-sha-512-parts (message)
  "What SHA-512 makes from a message, without the public words of the padding."
  (let ((public (list 0 (expt 2 63) (* 8 (length message))))
        (states (sha-2:make-states sha-2:*sha-512* message)))
    (check-digest message (second (first (last states))))

    (cons (cons "message" message)
          (loop for (schedule state) in states
                for number from 0
                for hidden = (remove-if (lambda (word) (member word public)) schedule)
                collect (cons (format nil "schedule ~D" number) (keep-words hidden))
                collect (cons (format nil "state ~D" number) (keep-words state))))))

(defun make-sponge-parts (message rate ending size)
  "The message and the state after each permutation, then the output."
  (multiple-value-bind (states output) (keccak:make-states message rate ending size)
    (values (cons (cons "message" message)
                  (loop for state in states
                        for number from 0
                        for name = (format nil "state ~D" number)
                        collect (cons name (keep-words state))
                        collect (cons (format nil "~A parted" name)
                                      (keep-words (map 'list #'part-lane state)))))
            output)))

(defun find-parts (parts &rest names)
  (loop for name in names
        collect (assoc name parts :test #'string=)))

(provide :kept-states)
