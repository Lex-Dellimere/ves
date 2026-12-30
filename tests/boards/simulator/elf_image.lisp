;;;; Reads the ELF files of 32 bits that the compiler writes.

(defpackage :elf-image
  (:use :cl :words :octets)
  (:export #:image #:load-image #:image-entry #:image-segments
           #:segment-start #:segment-load #:segment-data #:segment-held
           #:image-functions #:placed-function-start #:placed-function-size #:placed-function-name
           #:name-address))

(in-package :elf-image)

(defstruct segment
  "Held is the size in memory, which may be larger than the data."
  (start 0 :type word)
  (load 0 :type word)
  (data nil :type octets)
  (held 0 :type word))

(defstruct placed-function
  (start 0 :type word)
  (size 0 :type word)
  (name "" :type string))

(defstruct image
  (entry 0 :type word)
  (segments '() :type list)
  (functions '() :type list))

(defun read-words (data place count)
  (loop for index from 0 below count
        collect (read-little data (+ place (* 4 index)) 4)))

(defun check-kind (data path)
  (unless (and (> (length data) 52)
               (equalp (subseq data 0 5) #(#x7F #x45 #x4C #x46 1)))
    (error "~A is no 32 bit ELF file" path)))

(defun read-segment (data place)
  "The segment that a program header names, or NIL when it is not loaded."
  (destructuring-bind (kind offset start load stored held) (read-words data place 6)
    (when (= kind 1)
      (make-segment :start start
                    :load load
                    :data (subseq data offset (+ offset stored))
                    :held held))))

(defun read-segments (data)
  (loop with first = (read-little data 28 4)
        with size = (read-little data 42 2)
        for index from 0 below (read-little data 44 2)
        for segment = (read-segment data (+ first (* index size)))
        when segment
          collect segment))

(defun read-name (data place)
  (let ((end (position 0 data :start place)))
    (sb-ext:octets-to-string data :start place :end end :external-format :utf-8)))

(defun read-symbols (data start size names)
  (loop for place from (+ start 16) below (+ start size) by 16
        collect (destructuring-bind (name address length) (read-words data place 3)
                  (make-placed-function :start (logandc2 address 1)
                                        :size length
                                        :name (read-name data (+ names name))))))

(defun read-sections (data)
  "The headers of the sections, each as a list of ten words."
  (loop with first = (read-little data 32 4)
        with size = (read-little data 46 2)
        for index from 0 below (read-little data 48 2)
        collect (read-words data (+ first (* index size)) 10)))

(defun read-functions (data)
  (let* ((sections (read-sections data))
         (functions (loop for section in sections
                          for names = (fifth (nth (seventh section) sections))
                          when (= (second section) 2)
                            append (read-symbols data (fifth section) (sixth section) names))))
    (sort functions #'< :key #'placed-function-start)))

(defun load-image (path)
  (let ((data (read-octets path)))
    (check-kind data path)

    (make-image :entry (read-little data 24 4)
                :segments (read-segments data)
                :functions (read-functions data))))

(defun name-address (image address)
  "The function that holds an address and the step into it, or the address itself."
  (let ((found (find-if (lambda (function)
                          (let ((start (placed-function-start function)))
                            (< (1- start) address (+ start (placed-function-size function)))))
                        (image-functions image))))
    (if found
        (format nil "~A + ~A"
                (placed-function-name found)
                (write-hex (- address (placed-function-start found))))
        (write-hex address))))
