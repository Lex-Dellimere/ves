;;;; Sends more keys into a ring than it holds, and looks for one of them in the whole memory.

(defpackage :full-ring
  (:use :cl :ves-base :remote-core :secret-projects)
  (:export #:test-ring))

(in-package :full-ring)

(defparameter *machine-words*
  '("qemu-system-arm" "-icount" "shift=3,sleep=off" "-M" "netduinoplus2" "-display" "none"
    "-monitor" "none" "-serial" "null" "-semihosting-config" "enable=on,target=native"))

(defparameter *memory-start* #x20000000)

(defparameter *memory-size* #x1C000)

(defparameter *program-counter* 15)

(defparameter *piece-size* 8)

(defparameter *seconds-until-ready* 60)

(defun make-sent-key ()
  "The key that the program sends."
  (let ((key (make-array 32 :element-type '(unsigned-byte 8))))
    (dotimes (index 32 key)
      (setf (aref key index) (mod (+ #xA5 (* index 7)) 256)))))

(defun wait-until-ready (machine)
  (loop for line = (read-output-line machine :seconds *seconds-until-ready*)
        unless line
          do (error "the program ends before it is ready")
        until (contains "ready" line)))

(defun read-whole-memory (program)
  "The memory of the board once its program has dropped the keys."
  (let* ((port (find-free-port))
         (words (append *machine-words*
                        (list "-gdb" (format nil "tcp:127.0.0.1:~d" port) "-kernel" program))))
    (with-program (machine words :join-errors t)
      (wait-until-ready machine)

      (with-core (core port *program-counter*)
        (read-memory core *memory-start* *memory-size*)))))

(defun count-pieces (piece memory)
  (loop for place = (search piece memory) then (search piece memory :start2 (1+ place))
        while place
        count t))

(defun test-ring (compiler)
  "Looks for each eighth of the key. Seventeen keys go into a ring of sixteen places."
  (with-work-folder (folder)
    (let ((project (join-path folder "full_ring"))
          (key (make-sent-key)))
      (copy-folder (join-path *secrets-folder* "full_ring") project)

      (let ((memory (read-whole-memory (build-folder compiler project))))
        (loop for start from 0 below (length key) by *piece-size*
              for piece = (subseq key start (+ start *piece-size*))
              for count = (count-pieces piece memory)
              count t into looks
              when (plusp count)
                collect (format nil "the bytes from ~d of the key stand at ~d places" start count)
                  into complaints
              finally (return (values looks complaints)))))))
