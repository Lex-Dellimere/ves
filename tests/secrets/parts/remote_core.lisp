;;;; Talks with a core in QEMU over the remote protocol of GDB: registers, memory, steps and stops.

(defpackage :remote-core
  (:use :cl :ves-base)
  (:export #:remote-core #:core-refusal #:call-with-core #:with-core #:find-free-port
           #:read-register #:write-register #:find-register-number #:find-place
           #:read-description #:read-memory #:read-memory-if-there #:write-memory
           #:read-word #:write-word #:step-core #:run-to #:run-to-system-call
           #:run-through-reset #:reset-board))

(in-package :remote-core)

(defparameter *seconds-until-it-listens* 20)

(defparameter *most-seconds-of-silence* 100
  "A program that never comes to a breakpoint is a fault after this time.")

(defparameter *most-bytes-at-once* 1024)

(defparameter *local-host* #(127 0 0 1))

(define-condition core-refusal (error)
  ((command :initarg :command :reader read-command)
   (answer :initarg :answer :reader read-answer))
  (:report (lambda (refusal stream)
             (format stream "the core answers ~a to ~a"
                     (read-answer refusal) (cut-text (read-command refusal) 40)))))

(defstruct remote-core
  "The breakpoints are the places where the core stops. The program counter is a register number."
  stream
  program-counter
  (breakpoints '()))

(defun find-free-port ()
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind socket *local-host* 0)
           (nth-value 1 (sb-bsd-sockets:socket-name socket)))
      (sb-bsd-sockets:socket-close socket))))

(defun try-connecting (port)
  "A socket, or NIL when nothing listens yet."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (handler-case
        (progn
          (sb-bsd-sockets:socket-connect socket *local-host* port)
          socket)
      (sb-bsd-sockets:socket-error ()
        (sb-bsd-sockets:socket-close socket)
        nil))))

(defun connect-to (port)
  (loop repeat (* 50 *seconds-until-it-listens*)
        do (let ((socket (try-connecting port)))
             (when socket
               (return socket)))
           (sleep 0.02)
        finally (error "nothing listens at the port ~d" port)))

(defun add-up-codes (text)
  (mod (reduce #'+ text :key #'char-code) 256))

(defun send-packet (core text)
  (let ((stream (remote-core-stream core)))
    (format stream "$~a#~(~2,'0x~)" text (add-up-codes text))
    (finish-output stream)))

(defun repeat-last-letter (packet count-letter)
  "A star and a letter stand for more of the letter before them."
  (let ((letter (char packet (1- (length packet)))))
    (loop repeat (- (char-code count-letter) 29)
          do (vector-push-extend letter packet))))

(defun read-packet (core)
  "The text of the next packet, without the marks around it."
  (let ((stream (remote-core-stream core))
        (packet (make-array 64 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop until (char= (read-char stream) #\$))

    (loop for letter = (read-char stream)
          until (char= letter #\#)
          do (case letter
               (#\} (vector-push-extend (code-char (logxor 32 (char-code (read-char stream))))
                                        packet))
               (#\* (repeat-last-letter packet (read-char stream)))
               (t (vector-push-extend letter packet))))

    ;; Two digits of the sum follow. The connection does not lose bytes, so they are not checked.
    (read-char stream)
    (read-char stream)

    ;; A Linux program under QEMU sends a packet again until it reads a plus, which goes out in
    ;; front of the next command.
    (write-char #\+ stream)

    (coerce packet 'simple-string)))

(defun ask-core (core control &rest arguments)
  "Sends a command and gives the answer. An answer such as E14 is a refusal."
  (let ((command (apply #'format nil control arguments)))
    (send-packet core command)

    (let ((answer (read-packet core)))
      (when (and (= (length answer) 3) (char= (char answer 0) #\E))
        (error 'core-refusal :command command :answer answer))

      answer)))

(defun decode-hex (digits)
  (let ((bytes (make-array (floor (length digits) 2) :element-type '(unsigned-byte 8))))
    (dotimes (index (length bytes) bytes)
      (setf (aref bytes index)
            (parse-integer digits :start (* 2 index) :end (+ 2 (* 2 index)) :radix 16)))))

(defun encode-hex (bytes)
  (format nil "~(~{~2,'0x~}~)" (coerce bytes 'list)))

(defun join-bytes (bytes)
  "The number that the bytes hold, with the lowest first."
  (loop for byte across bytes
        for shift from 0 by 8
        sum (ash byte shift)))

(defun split-number (number size)
  (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
    (dotimes (index size bytes)
      (setf (aref bytes index) (ldb (byte 8 (* 8 index)) number)))))

(defun read-register (core number)
  (join-bytes (decode-hex (ask-core core "p~x" number))))

(defun write-register (core number value &optional (size 4))
  (ask-core core "P~x=~a" number (encode-hex (split-number value size))))

(defun read-description (core file)
  "A file in which QEMU describes registers. It comes in parts, and the last one begins with l."
  (loop with text = ""
        for answer = (ask-core core "qXfer:features:read:~a:~x,800" file (length text))
        do (setf text (concatenate 'string text (subseq answer 1)))
        until (char= (char answer 0) #\l)
        finally (return text)))

(defun find-register-number (core file name)
  "The number of a register that has none of its own, out of the file in which QEMU lists it."
  (let* ((text (read-description core file))
         (place (search (format nil "name=\"~a\"" name) text))
         (number-place (and place (search "regnum=\"" text :start2 place))))
    (unless number-place
      (error "~a lists no register ~a" file name))

    (parse-integer text :start (+ number-place 8) :junk-allowed t)))

(defun read-memory (core place size)
  (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
    (loop for start from 0 below size by *most-bytes-at-once*
          for count = (min *most-bytes-at-once* (- size start))
          do (replace bytes
                      (decode-hex (ask-core core "m~x,~x" (+ place start) count))
                      :start1 start))

    bytes))

(defun read-memory-if-there (core place size)
  "NIL when nothing is mapped at the place."
  (handler-case (read-memory core place size)
    (core-refusal () nil)))

(defun write-memory (core place bytes)
  (loop for start from 0 below (length bytes) by *most-bytes-at-once*
        for part = (subseq bytes start (min (length bytes) (+ start *most-bytes-at-once*)))
        do (ask-core core "M~x,~x:~a" (+ place start) (length part) (encode-hex part))))

(defun read-word (core place)
  (join-bytes (read-memory core place 4)))

(defun write-word (core place value)
  (write-memory core place (split-number value 4)))

(defun set-breakpoint (core place)
  (ask-core core "Z0,~x,2" place)
  (push place (remote-core-breakpoints core)))

(defun remove-breakpoint (core place)
  (ask-core core "z0,~x,2" place)
  (setf (remote-core-breakpoints core)
        (remove place (remote-core-breakpoints core) :count 1)))

(defun find-place (core)
  (read-register core (remote-core-program-counter core)))

(defun step-core (core)
  "Runs one instruction."
  (ask-core core "s"))

(defun leave-breakpoint (core)
  "QEMU stops again at once when the core stands on a breakpoint, so it takes one step first."
  (let ((place (find-place core)))
    (when (member place (remote-core-breakpoints core))
      (ask-core core "z0,~x,2" place)
      (step-core core)
      (ask-core core "Z0,~x,2" place))))

(defun continue-core (core)
  "Runs to the next breakpoint and gives its place."
  (leave-breakpoint core)

  (if (member (find-place core) (remote-core-breakpoints core))
      (find-place core)
      (progn
        (ask-core core "c")
        (find-place core))))

(defun run-to (core place &optional (times 1))
  "Runs until the core has come to a place so many times."
  (set-breakpoint core place)

  (loop repeat times
        do (continue-core core))

  (remove-breakpoint core place))

(defun run-to-system-call (core number)
  "Runs a Linux program until it asks for the system call."
  (ask-core core "QCatchSyscalls:1;~x" number)
  (leave-breakpoint core)

  (let ((answer (ask-core core "c")))
    (unless (contains "syscall_entry" answer)
      (error "the program does not come to the system call ~d: ~a" number answer))))

(defun run-through-reset (core place)
  "Runs to the first place of a reset that was asked for. The reset may come at any time and leaves
the core on that place, so nothing steps over the breakpoint."
  (set-breakpoint core place)
  (ask-core core "c")
  (remove-breakpoint core place))

(defun reset-board (core)
  "The monitor answers with texts in packets of their own, and then with OK."
  (send-packet core (format nil "qRcmd,~a" (encode-hex (map 'vector #'char-code "system_reset"))))

  (loop until (string= (read-packet core) "OK")))

(defun call-with-core (function port program-counter)
  (let* ((socket (connect-to port))
         (stream (sb-bsd-sockets:socket-make-stream socket
                                                    :input t
                                                    :output t
                                                    :buffering :full
                                                    :timeout *most-seconds-of-silence*
                                                    :external-format :latin-1))
         (core (make-remote-core :stream stream :program-counter program-counter)))
    (unwind-protect
         (progn
           (ask-core core "?")
           (funcall function core))
      (sb-bsd-sockets:socket-close socket :abort t))))

(defmacro with-core ((core port program-counter) &body body)
  "Binds the core that QEMU offers at the port. It stands still between the commands."
  `(call-with-core (lambda (,core) ,@body) ,port ,program-counter))
