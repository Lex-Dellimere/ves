;;;; The published vectors and made cases for each kind of driver, and the two forms that they take.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))
(require :cipher-seals (merge-pathnames "../groups/ciphers/seals.lisp" *load-truename*))

(defpackage :unit-questions
  (:use :cl :octets :questions :groups :seeded-random)
  (:import-from :openssl-digests #:compute-digest)
  (:export #:list-kind-questions #:take-each #:pack-in-words #:pack-in-octets #:read-word-answers))

(in-package :unit-questions)

(defconstant +field-count+ 5)

(defparameter *most-octets* '(2048 2048 65536 2048 2048)
  "The room of a test program for each field.")

(defun fits-program (question)
  (every (lambda (field most) (<= (length field) most))
         (question-fields question)
         *most-octets*))

(defun ask-for-agreement ()
  "Whether the unit and the library give the same."
  (make-question "the unit agrees" 4 '() (octets 1)))

(defun list-lengths ()
  "Hashes of 0 to 130 bytes: whole, in parts, and two after another."
  (loop with chance = (make-chance "units")
        for size from 0 to 130
        for one = (draw-bytes chance size)
        for two = (draw-bytes chance (- 130 size))
        for digest = (compute-digest "SHA256" one)
        collect (make-question (format nil "length ~D" size) 1 (list one) digest)
        collect (make-question (format nil "length ~D in parts" size) 2 (list one) digest)
        collect (make-question (format nil "two hashes at ~D" size)
                               3
                               (list one two)
                               (join-octets (compute-digest "SHA256" two)
                                            digest
                                            (compute-digest "SHA256" (octets))))))

(defun list-hashing ()
  (let ((group (find-group "hashes")))
    (cons (ask-for-agreement)
          (append (loop for question in (funcall (group-list-questions group))
                        when (and (search "Msg.rsp" (question-name question))
                                  (fits-program question))
                          collect question)
                  (list-lengths)))))

(defun list-sealing ()
  (cons (ask-for-agreement)
        (remove-if-not #'fits-program (cipher-seals:list-ccm (make-chance "units")))))

(defun list-kind-questions (kind)
  (cond ((string= kind "hashing") (list-hashing))
        ((string= kind "sealing") (list-sealing))
        (t (error "no questions are of the kind ~A" kind))))

(defun take-each (step questions)
  "The first question and each one that comes so many places later."
  (loop for question in questions
        for index from 0
        when (zerop (mod index step))
          collect question))

(defun list-all-fields (question)
  (append (question-fields question)
          (loop repeat (- +field-count+ (length (question-fields question)))
                collect (octets))))

(defun fill-word (octets)
  "Zeros up to a whole number of words."
  (join-octets octets (make-octets (mod (- (length octets)) 4))))

(defun pack-in-words (question)
  "As the mailbox gives it."
  (join-list (cons (write-little (question-work question) 4)
                   (loop for field in (list-all-fields question)
                         collect (write-little (length field) 4)
                         collect (fill-word field)))))

(defun pack-in-octets (question)
  "As a program reads it from its input."
  (join-list (cons (write-little (question-work question) 1)
                   (loop for field in (list-all-fields question)
                         collect (write-little (length field) 2)
                         collect field))))

(defun read-word-answers (given)
  "The answers that a program has put into the mailbox."
  (loop with place = 0
        while (<= (+ place 4) (length given))
        collect (let* ((first (+ place 4))
                       (size (read-little (subseq given place first)))
                       (end (min (+ first size) (length given))))
                  (setf place (+ first size (mod (- size) 4)))
                  (subseq given first end))))

(provide :unit-questions)
