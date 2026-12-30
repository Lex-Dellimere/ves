;;;; Questions with the answers that the library must give when one step of its work goes wrong.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../models/p_256.lisp" *load-truename*))
(require :ecdsa (merge-pathnames "../models/ecdsa.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :curve-works (merge-pathnames "../groups/curves/works.lisp" *load-truename*))
(require :curve-signatures (merge-pathnames "../groups/curves/signatures.lisp" *load-truename*))
(require :prime-curve-works
         (merge-pathnames "../groups/prime_curves/works.lisp" *load-truename*))
(require :prime-curve-keys (merge-pathnames "../groups/prime_curves/keys.lisp" *load-truename*))
(require :prime-curve-agreements
         (merge-pathnames "../groups/prime_curves/agreements.lisp" *load-truename*))

(defpackage :expected
  (:use :cl :octets :questions :groups :seeded-random)
  (:export #:list-wrong-images #:list-spoiled-signatures #:list-undecoded-keys
           #:list-answers-at-infinity #:list-spoiled-digests #:list-second-numbers
           #:list-wrong-roots #:list-images-for-others))

(in-package :expected)

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun expect (question wanted)
  "The same question with another answer."
  (make-question (question-name question) (question-work question) (question-fields question)
                 wanted))

(defun is-accepted (question)
  (equalp (question-wanted question) *yes*))

(defparameter *wrong-images*
  '(("signature changed" 6)
    ("another key" 1)
    ("changed after signing" 3)
    ("image changed" 6)
    ("digest signed wrong" 1)))

(defparameter *images-for-others*
  '(("room too small" 1)
    ("too old" 1)
    ("entry at the end" 1)
    ("algorithm signed wrong" 1)
    ("vendor signed wrong" 1)
    ("class signed wrong" 1)))

(defun choose-images (kinds)
  "The first few questions about each kind of image."
  (loop with questions = (funcall (group-list-questions (find-group "boot")))
        for (words count) in kinds
        append (loop for question in questions
                     when (search words (question-name question))
                       collect question into found
                     until (= (length found) count)
                     finally (return found))))

(defun list-wrong-images ()
  (choose-images *wrong-images*))

(defun list-images-for-others ()
  "Signed images that the policy of this device refuses."
  (choose-images *images-for-others*))

(defun list-spoiled-signatures ()
  "Signing gives no signature of Ed25519 that is wrong."
  (loop for question in (curve-signatures:list-drawn-signatures (make-chance 25519))
        collect (expect question (make-octets 65))))

(defun list-undecoded-keys ()
  "A right signature of Ed25519 counts for nothing under a key that does not decode."
  (loop for question in (curve-signatures:list-published-signatures)
        when (member (question-work question)
                     (list curve-works:+verify+ curve-works:+verify-pieces+))
          collect (expect question *no*)))

(defun list-answers-at-infinity ()
  "An agreement whose product is the point at infinity."
  (loop for scalar in (list 1 2 (1- p-256:*order*))
        collect (prime-curve-agreements:ask-for-agreement
                 (format nil "agreement with ~(~X~)" scalar)
                 (p-256:pack-numbers scalar)
                 prime-curve-keys:*base-key*
                 nil)))

(defun list-signing-questions (answer)
  "ECDSA with random bytes and without. answer takes the scalar, the digest and those bytes."
  (loop with chance = (make-chance 31)
        for index below 4
        for scalar = (draw-range chance 1 p-256:*order*)
        for digest = (draw-bytes chance 32)
        for extra = (draw-bytes chance (if (oddp index) 32 0))
        collect (make-question (format nil "signature ~D" index)
                               prime-curve-works:+sign+
                               (list (p-256:pack-numbers scalar) digest extra)
                               (funcall answer scalar digest extra))))

(defun list-spoiled-digests ()
  (list-signing-questions (lambda (scalar digest extra)
                            (declare (ignore scalar digest extra))

                            prime-curve-works:*refused*)))

(defun list-second-numbers ()
  "The first secret number is not below the order, so signing takes the second one."
  (list-signing-questions (lambda (scalar digest extra)
                            (ecdsa:sign-digest scalar digest :extra extra :skipped 1))))

(defun list-wrong-roots ()
  "Every right signature of SLH-DSA that comes in one piece."
  (loop for question in (funcall (group-list-questions (find-group "slh_dsa")))
        when (and (is-accepted question)
                  (= (length (question-fields question)) 4)
                  (not (search "in parts" (question-name question))))
          collect (expect question *no*)))

(provide :expected)
