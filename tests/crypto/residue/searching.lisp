;;;; Looks for parts of a secret in registers and memory.

(defpackage :searching
  (:use :cl)
  (:export #:+word+ #:+window+ #:count-windows #:find-words))

(in-package :searching)

(defconstant +word+ 4)
(defconstant +window+ 8)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defstruct (index (:constructor make-index ()))
  "The words of a secret and what belongs to each. The filter spares most places the table."
  (filter (make-array 65536 :element-type 'bit :initial-element 0) :type (simple-bit-vector 65536))
  (table (make-hash-table)))

(defun add-to-index (index word thing)
  (setf (sbit (index-filter index) (ldb (byte 16 0) word)) 1)
  (push thing (gethash word (index-table index))))

(declaim (inline read-word))

(defun read-word (octets place)
  "Four bytes as a number, highest first."
  (declare (type octets octets)
           (type (unsigned-byte 40) place)
           (optimize speed (safety 0)))

  (logior (ash (aref octets place) 24)
          (ash (aref octets (+ place 1)) 16)
          (ash (aref octets (+ place 2)) 8)
          (aref octets (+ place 3))))

(defun turn-word (word)
  "The same bytes, lowest first."
  (loop for shift from 0 to 24 by 8
        sum (ash (ldb (byte 8 shift) word) (- 24 shift))))

(defun visit-places (index memory visit)
  "Calls visit with each place that holds a word of the index, and with all that belongs to it."
  (declare (type octets memory)
           (type function visit)
           (optimize speed))

  (let ((filter (index-filter index))
        (table (index-table index)))
    (loop for place of-type (unsigned-byte 40) from 0 to (- (length memory) +word+)
          for word of-type (unsigned-byte 32) = (read-word memory place)
          when (= 1 (sbit filter (logand word #xFFFF)))
            do (let ((things (gethash word table)))
                 (when things
                   (funcall visit place things))))))

(defun count-windows (memory secret)
  "At how many places eight bytes in a row of the secret stand in the memory."
  (let ((index (make-index))
        (count 0))
    (loop for start from 0 to (- (length secret) +window+)
          do (add-to-index index (read-word secret start) start))

    (visit-places index memory
                  (lambda (place starts)
                    (when (and (<= (+ place +window+) (length memory))
                               (loop for start in starts
                                     thereis (not (mismatch memory secret
                                                            :start1 place
                                                            :end1 (+ place +window+)
                                                            :start2 start
                                                            :end2 (+ start +window+)))))
                      (incf count))))

    count))

(defun index-pairs (first second)
  "The words of the first secret, each with the word of the second that stands at the same place.
Words count in both orders of their bytes."
  (let ((index (make-index)))
    (loop for start from 0 to (- (length first) +word+)
          for one = (read-word first start)
          for two = (read-word second start)
          unless (= one two)
            do (add-to-index index one two)
               (add-to-index index (turn-word one) (turn-word two)))

    index))

(defun find-words (one two first second)
  "The places where one holds a word of the first secret and two holds the same of the second."
  (let ((places '())
        (last (- (length two) +word+)))
    (when (= (length first) (length second))
      (visit-places (index-pairs first second) one
                    (lambda (place words)
                      (when (and (<= place last)
                                 (member (read-word two place) words))
                        (push place places)))))

    (nreverse places)))

(provide :searching)
