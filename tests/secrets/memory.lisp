;;;; Reads memory from inside and from outside of a program that holds or has used up a secret.

(defpackage :secret-memory
  (:use :cl :ves-base :secret-projects :secret-linux)
  (:export #:test-raw #:test-remains))

(in-package :secret-memory)

(defparameter *plain-reads* '("plain_value_beside_it.ves" "header_beside_a_key.ves")
  "The programs that read only plain values, and have to print them.")

(defparameter *plain-values* '("6" "8" "3"))

(defparameter *secret-read-code* "V0906")

(defparameter *key-size* 32)

(defparameter *piece-size* 4)

(defparameter *largest-part* (expt 2 28))

(defparameter *seconds-until-it-speaks* 20)

(defun judge-raw-read (compiler folder target name)
  "A raw read that touches the secret must be a fault."
  (let* ((built (build-source-file compiler folder target (join-path "raw" name)))
         (said (when (built-program built)
                 (outcome-output (run-on-target (built-program built) target)))))
    (cond
      ((null said)
       (format nil "~a does not compile for ~a: ~a"
               name target (cut-text (built-messages built) 200)))
      ((member name *plain-reads* :test #'string=)
       (unless (equal (split-words said) *plain-values*)
         (format nil "~a gives ~s on ~a" name (cut-text said 80) target)))
      ((not (contains *secret-read-code* said))
       (format nil "~a gives ~s on ~a" name (cut-text said 80) target)))))

(defun test-raw (compiler)
  (collect-complaints (lambda (folder item)
                        (destructuring-bind (target name) item
                          (judge-raw-read compiler folder target name)))
                      (loop for target in *target-names*
                            append (loop for name in (list-files (join-path *secrets-folder* "raw")
                                                                 :pattern "*.ves")
                                         collect (list target name)))))

(defun draw-key ()
  (with-open-file (stream "/dev/urandom" :element-type '(unsigned-byte 8))
    (let ((key (make-array *key-size* :element-type '(unsigned-byte 8))))
      (read-sequence key stream)

      key)))

(defun list-written-parts (id)
  "The start and the size of each part of memory that a process may write."
  (loop for line in (split-lines (decode-text (read-stream-bytes (format nil "/proc/~d/maps" id))))
        for (span rights) = (split-words line)
        for (start end) = (mapcar (lambda (digits) (parse-integer digits :radix 16))
                                  (split-text span "-"))
        when (and (find #\w rights) (<= (- end start) *largest-part*))
          collect (cons start (- end start))))

(defun read-stream-bytes (path)
  "The files of a process have no size, so they are read until their end."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (coerce (loop for byte = (read-byte stream nil)
                  while byte
                  collect byte)
            '(vector (unsigned-byte 8)))))

(defun read-process-memory (id start size)
  (with-open-file (stream (format nil "/proc/~d/mem" id) :element-type '(unsigned-byte 8))
    (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
      (file-position stream start)
      (read-sequence bytes stream)

      bytes)))

(defun list-pieces (key)
  (loop for start from 0 below (length key) by *piece-size*
        collect (subseq key start (+ start *piece-size*))))

(defun find-pieces (id key)
  "The first place of each piece of the key in each part of memory that holds it."
  (loop for (start . size) in (list-written-parts id)
        for bytes = (read-process-memory id start size)
        append (loop for piece in (list-pieces key)
                     for place = (search piece bytes)
                     when place
                       collect (+ start place))))

(defun find-left-pieces (program)
  "Gives the program a key, waits for the word that it prints when the key is gone, and looks."
  (let ((key (draw-key)))
    (with-program (running (list program))
      (send-input running key)
      (close-input running)

      (unless (plusp (length (read-output-piece running :seconds *seconds-until-it-speaks*)))
        (error "the program ended before it printed its word"))

      (find-pieces (program-id running) key))))

(defun judge-remains (compiler folder name)
  (let ((built (build-source-file compiler
                                  folder
                                  "LinuxX86_64"
                                  (join-path "remains" name "src" "main.ves")
                                  :restarts 3)))
    (if (built-program built)
        (let ((places (find-left-pieces (built-program built))))
          (when places
            (format nil "~a leaves ~d pieces of the key, the first at #x~x"
                    name (length places) (first places))))
        (format nil "~a does not build: ~a" name (cut-text (built-messages built) 200)))))

(defun test-remains (compiler)
  "Each program reads a key, gets rid of it, prints a word and waits."
  (collect-complaints (lambda (folder name) (judge-remains compiler folder name))
                      (list-folders (join-path *secrets-folder* "remains"))))
