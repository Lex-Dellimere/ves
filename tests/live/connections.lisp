;;;; Connections that a test makes itself: to a server of the debugger, and as a server that knows
;;;; less than ours.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defpackage :connections
  (:use :cl :ves-base)
  (:export #:find-free-port #:leave-server #:with-plain-server))

(in-package :connections)

(defparameter *this-computer* #(127 0 0 1))

(defun find-free-port ()
  "A port that nobody holds at the moment."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind socket *this-computer* 0)
           (nth-value 1 (sb-bsd-sockets:socket-name socket)))
      (sb-bsd-sockets:socket-close socket))))

(defun open-byte-stream (socket)
  (sb-bsd-sockets:socket-make-stream socket
                                     :input t
                                     :output t
                                     :element-type '(unsigned-byte 8)
                                     :timeout 10
                                     :auto-close t))

(defun send-text (stream text)
  (write-sequence (encode-text text) stream)
  (finish-output stream))

;;; A client that joins and lets go

(defun leave-server (port)
  "Joins a server and lets go, and waits until the server has hung up first."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (sb-bsd-sockets:socket-connect socket *this-computer* port)

    (with-open-stream (stream (open-byte-stream socket))
      (send-text stream "$D#44")

      (loop while (read-byte stream nil)))))

;;; A server that knows the start of the protocol of GDB and no command for traces

(defparameter *known-answers*
  (list (cons "QStartNoAckMode" "OK")
        (cons "g" (make-string 136 :initial-element #\0))
        (cons "D" "OK")))

(defun find-answer (packet)
  (or (cdr (assoc packet *known-answers* :test #'string=))
      ""))

(defun write-packet (text)
  (format nil "$~A#~(~2,'0X~)" text (mod (reduce #'+ (encode-text text)) 256)))

(defun read-packet (stream)
  "The text between $ and #, or NIL at the end. The two digits behind it are left out."
  (loop for byte = (read-byte stream nil)
        while (and byte (/= byte (char-code #\$)))
        finally (unless byte
                  (return-from read-packet nil)))

  (let ((text (coerce (loop for byte = (read-byte stream)
                            until (= byte (char-code #\#))
                            collect (code-char byte))
                      'string)))
    (read-byte stream)
    (read-byte stream)

    text))

(defun answer-packets (stream)
  (loop for packet = (read-packet stream)
        while packet
        do (send-text stream (write-packet (find-answer packet)))))

(defun serve-one-client (listener)
  (with-open-stream (stream (open-byte-stream (sb-bsd-sockets:socket-accept listener)))
    (ignore-errors (answer-packets stream))))

(defun call-with-plain-server (function path)
  (let ((listener (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind listener path)
           (sb-bsd-sockets:socket-listen listener 1)

           (let ((thread (sb-thread:make-thread #'serve-one-client :arguments (list listener))))
             (multiple-value-prog1 (funcall function)
               (sb-thread:join-thread thread :default nil :timeout 10))))
      (sb-bsd-sockets:socket-close listener))))

(defmacro with-plain-server ((path) &body body)
  "Such a server listens at the path beside the body and takes one client."
  `(call-with-plain-server (lambda () ,@body) ,path))
