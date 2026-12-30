;;;; What a stopped Linux program has in its registers, its stack and its static memory.

(defpackage :rests
  (:use :cl :ves-base :remote-core :user-core)
  (:export #:rest-of-run #:rest-of-run-pointer #:list-written-segments #:read-rest
           #:list-different-registers #:list-different-pages #:list-different-statics))

(in-package :rests)

(defparameter *stack-size* 65536
  "So many bytes below and above the stack pointer are compared.")

(defparameter *page-size* 4096)

(defstruct rest-of-run
  "Pairs of names and values, pairs of places and pages, and lists of bytes."
  pointer
  registers
  pages
  statics)

(defun list-written-segments (program)
  "The place and the size of each part of memory that the program may write."
  (loop for line in (split-lines (outcome-output (run-program (list "readelf" "-lW" program))))
        for words = (split-words line)
        when (and (equal (first words) "LOAD")
                  (find #\W (join-texts (butlast (nthcdr 6 words)))))
          collect (cons (parse-integer (third words) :start 2 :radix 16)
                        (parse-integer (sixth words) :start 2 :radix 16))))

(defun read-stack-pages (core pointer)
  (loop for place from (logandc2 (- pointer *stack-size*) (1- *page-size*))
          below (+ pointer *stack-size*) by *page-size*
        collect (cons place (read-memory-if-there core place *page-size*))))

(defun read-rest (core target segments)
  (let ((pointer (read-user-stack-pointer core target)))
    (make-rest-of-run :pointer pointer
                      :registers (read-all-registers core)
                      :pages (read-stack-pages core pointer)
                      :statics (loop for (place . size) in segments
                                     collect (read-memory core place size)))))

(defun list-different-registers (one two)
  (loop for (name . value) in (rest-of-run-registers one)
        for (nil . other-value) in (rest-of-run-registers two)
        unless (eql value other-value)
          collect (format nil "register ~a" name)))

(defun list-different-places (page other-page)
  "The places of the bytes that differ. A page that is missing in one run counts as one."
  (destructuring-bind (start . bytes) page
    (let ((other-bytes (cdr other-page)))
      (cond
        ((and bytes other-bytes)
         (loop for byte across bytes
               for other-byte across other-bytes
               for place from start
               unless (= byte other-byte)
                 collect place))
        ((or bytes other-bytes) (list start))))))

(defun list-different-pages (one two)
  (loop for page in (rest-of-run-pages one)
        for other-page in (rest-of-run-pages two)
        for places = (list-different-places page other-page)
        when places
          collect (format nil "~d bytes of the stack from sp~@d"
                          (length places) (- (first places) (rest-of-run-pointer one)))))

(defun list-different-statics (one two most-bytes)
  "So many bytes may differ."
  (loop for bytes in (rest-of-run-statics one)
        for other-bytes in (rest-of-run-statics two)
        for count = (count nil (map 'list #'= bytes other-bytes))
        when (> count most-bytes)
          collect (format nil "~d bytes of static memory" (- count most-bytes))))
