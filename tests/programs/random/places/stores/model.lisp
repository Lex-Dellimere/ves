;;;; What is taken from a store, and what is wrong with the lines that a program logs about it.

(defpackage :stores-model
  (:use :cl :routines)
  (:import-from :ves-base/texts #:split-words)
  (:export #:*header-size* #:*last-seat* #:*taken* #:*refused* #:*whole* #:*spoilt*
           #:judge-lines))

(in-package :stores-model)

(defparameter *header-size* 8)

(defparameter *last-seat* 99)

;; The first number of a line that the program logs.
(defparameter *taken* 1)

(defparameter *refused* 2)

(defparameter *whole* 3)

(defparameter *spoilt* 4)

(defstruct taken-space
  seat
  start
  length)

(defstruct store
  "The spaces stand in the order in which their seats came."
  size
  low
  (spaces '()))

(defun round-size (size)
  (* 8 (floor (+ size 7) 8)))

(defun find-space (store seat)
  (find seat (store-spaces store) :key #'taken-space-seat))

(defun keep-space (store seat start length)
  "Sets the space of a seat. A seat that has none goes to the end of the list."
  (let ((known (find-space store seat)))
    (if known
        (setf (taken-space-start known) start
              (taken-space-length known) length)
        (setf (store-spaces store)
              (append (store-spaces store)
                      (list (make-taken-space :seat seat :start start :length length)))))))

(defun find-end (space)
  (+ (taken-space-start space) (taken-space-length space)))

(defun stands-before (one two)
  (if (= (taken-space-start one) (taken-space-start two))
      (< (taken-space-length one) (taken-space-length two))
      (< (taken-space-start one) (taken-space-start two))))

(defun find-gaps (store)
  "The free bytes from each end of a space to the header of the next, by that end."
  (let* ((spaces (sort (copy-list (store-spaces store)) #'stands-before))
         (ends (cons (store-low store) (mapcar #'find-end spaces)))
         (begins (append (loop for space in spaces
                               collect (- (taken-space-start space) *header-size*))
                         (list (+ (store-low store) (store-size store)))))
         (gaps (make-hash-table)))
    (loop for end in ends
          for begin in begins
          do (setf (gethash end gaps) (- begin end)))

    gaps))

(defun is-misplaced (store start size)
  (or (/= (mod start 8) 0)
      (< start (+ (store-low store) *header-size*))
      (> (+ start size) (+ (store-low store) (store-size store)))))

(defun find-touching (store start size)
  (find-if (lambda (space)
             (and (< start (find-end space))
                  (< (taken-space-start space) (+ start size))))
           (store-spaces store)))

(defun keep-rounded (store seat start size)
  "A rest of 8 bytes has room for a header alone, so it goes with the space before it."
  (let ((rounded (round-size size)))
    (keep-space store seat start rounded)

    (let ((left-over (gethash (+ start rounded) (find-gaps store))))
      (when (<= left-over *header-size*)
        (keep-space store seat start (+ rounded left-over))))))

(defun take-space (store seat start size)
  "What is wrong with a space that was given out, or nothing."
  (let ((other (find-touching store start size)))
    (cond ((is-misplaced store start size)
           (format nil "a space of ~d bytes stands at ~d" size (- start (store-low store))))
          (other
           (format nil "the spaces of seats ~d and ~d touch" seat (taken-space-seat other)))
          (t
           (keep-rounded store seat start size)
           nil))))

(defun refuse-size (store size)
  (let ((gap (loop for free being the hash-values of (find-gaps store)
                   maximize free)))
    (when (>= gap (+ (round-size size) *header-size*))
      (format nil "~d bytes are refused, though a gap has ~d" size gap))))

(defun give-back (store seat kind)
  (let ((known (find-space store seat)))
    (setf (store-spaces store) (remove known (store-spaces store)))

    (unless (and known (= kind *whole*))
      (format nil "the space of seat ~d is spoilt" seat))))

(defun follow-step (store kind seat start size)
  (cond ((= kind *taken*) (take-space store seat start size))
        ((= kind *refused*) (refuse-size store size))
        (t (give-back store seat kind))))

(defun find-wrong-step (store steps)
  (loop for (kind seat start size) in steps
        for number from 1
        for wrong = (follow-step store kind seat start size)
        when wrong
          return (format nil "step ~d: ~a" number wrong)))

(defun read-numbers (line)
  (mapcar #'parse-integer (remove "" (split-words line) :test #'string=)))

(defun judge-steps (size steps)
  "The last step takes the whole store, which tells where the store starts."
  (let ((last-step (first (last steps))))
    (if (equal (subseq last-step 0 2) (list *taken* *last-seat*))
        (find-wrong-step (make-store :size size :low (- (third last-step) *header-size*))
                         (butlast steps))
        "the whole store isn't free at the end")))

(defun judge-lines (size lines)
  "What is wrong with the lines that a program with a store of this size logged, or nothing."
  (let ((fault (position "fault" lines :test #'string=)))
    (if fault
        (format nil "a fault after ~d steps" fault)
        (judge-steps size (mapcar #'read-numbers lines)))))
