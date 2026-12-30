;;;; The remote protocol of a debugger, over the socket that QEMU offers.

(require :sb-bsd-sockets)

(defpackage :debugger
  (:use :cl :sb-bsd-sockets)
  (:export #:port #:open-port #:close-port #:ask #:send-packets #:receive #:read-memory
           #:write-memory #:no-memory #:parse-octets #:print-octets))

(in-package :debugger)

(defconstant +wait+ 1/50)

(define-condition no-memory (error)
  ((address :initarg :address :reader read-address)
   (size :initarg :size :reader read-size))
  (:report (lambda (fault stream)
             (format stream "~D bytes at #x~(~X~) are no memory"
                     (read-size fault) (read-address fault)))))

(defstruct port
  "A QEMU that runs a single program sends each answer again until it is confirmed."
  socket stream confirms)

(defun connect-socket (path)
  "nil if nobody listens at the path yet."
  (let ((socket (make-instance 'local-socket :type :stream)))
    (handler-case (progn
                    (socket-connect socket path)
                    socket)
      (socket-error ()
        (socket-close socket)
        nil))))

(defun wait-for-socket (path tries)
  (loop repeat tries
        for socket = (connect-socket path)
        when socket
          return socket
        do (sleep +wait+)
        finally (error "nobody listens at ~A" path)))

(defun open-port (path &key confirms (tries 500) (seconds 60))
  "An answer has to come within the seconds."
  (let* ((socket (wait-for-socket path tries))
         (port (make-port :socket socket
                          :confirms confirms
                          :stream (socket-make-stream socket
                                                      :input t
                                                      :output t
                                                      :buffering :full
                                                      :timeout seconds
                                                      :element-type '(unsigned-byte 8)))))
    (ask port "QStartNoAckMode")
    (send-text port "+")
    (finish-output (port-stream port))

    port))

(defun close-port (port)
  (close (port-stream port) :abort t)
  (socket-close (port-socket port)))

(defun send-text (port text)
  (loop for character across text
        do (write-byte (char-code character) (port-stream port))))

(defun send-packets (port &rest all-words)
  "QEMU answers the packets in their order."
  (dolist (words all-words)
    (let ((sum (reduce #'+ words :key #'char-code)))
      (send-text port (format nil "$~A#~(~2,'0X~)" words (ldb (byte 8 0) sum)))))

  (finish-output (port-stream port)))

(defun skip-to (stream wanted)
  "Whether the byte came."
  (loop for octet = (read-byte stream nil)
        while octet
        thereis (= octet (char-code wanted))))

(defun receive (port)
  "The text of the next packet, or nil if the other side is gone."
  (let ((stream (port-stream port)))
    (when (skip-to stream #\$)
      (let ((text (with-output-to-string (text)
                    (loop for octet = (read-byte stream)
                          until (= octet (char-code #\#))
                          do (write-char (code-char octet) text)))))
        (read-byte stream)
        (read-byte stream)

        (when (port-confirms port)
          (send-text port "+")
          (finish-output stream))

        text))))

(defun ask (port words)
  (send-packets port words)
  (receive port))

(defun parse-octets (digits)
  "Bytes from pairs of hexadecimal digits."
  (let ((octets (make-array (floor (length digits) 2) :element-type '(unsigned-byte 8))))
    (dotimes (index (length octets) octets)
      (setf (aref octets index)
            (parse-integer digits :start (* 2 index) :end (* 2 (1+ index)) :radix 16)))))

(defun print-octets (octets)
  (format nil "~(~{~2,'0X~}~)" (coerce octets 'list)))

(defun read-memory (port address size)
  (let ((digits (ask port (format nil "m~(~X,~X~)" address size))))
    (unless (= (length digits) (* 2 size))
      (error 'no-memory :address address :size size))

    (parse-octets digits)))

(defun write-memory (port address octets)
  (let ((words (format nil "M~(~X,~X~):~A" address (length octets) (print-octets octets))))
    (unless (string= (ask port words) "OK")
      (error 'no-memory :address address :size (length octets)))))

(provide :debugger)
