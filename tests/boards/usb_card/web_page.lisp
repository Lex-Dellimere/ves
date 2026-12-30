;;;; Asks a web server for a page as a browser does, over a socket.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defpackage :web-page
  (:use :cl :ves-base)
  (:export #:ask-page #:answer-status #:answer-body))

(in-package :web-page)

(defconstant +port+ 80)
(defconstant +patience+ 60 "The seconds that an answer may take.")

(defparameter *line-end* (coerce '(#\Return #\Newline) 'string))

(defstruct answer
  status
  body)

(defun write-question (stream path method host)
  (format stream "~A ~A HTTP/1.1~AHost: ~A~A" method path *line-end* host *line-end*)
  (format stream "Content-Length: 0~AConnection: close~A~A" *line-end* *line-end* *line-end*)
  (finish-output stream))

(defun read-to-end (stream)
  (with-output-to-string (text)
    (loop for character = (read-char stream nil)
          while character
          do (write-char character text))))

(defun read-answer (text)
  "The status is the second word, and the body stands behind the first empty line."
  (let ((body-start (search (concatenate 'string *line-end* *line-end*) text)))
    (unless body-start
      (error "the answer has no end of its front: ~S" (cut-text text 80)))

    (make-answer :status (parse-integer (second (split-words text)))
                 :body (subseq text (+ body-start 4)))))

(defun ask-over-socket (socket host path method)
  (sb-bsd-sockets:socket-connect socket (sb-bsd-sockets:make-inet-address host) +port+)

  (let ((stream (sb-bsd-sockets:socket-make-stream socket
                                                   :input t
                                                   :output t
                                                   :external-format :utf-8)))
    (write-question stream path method host)
    (read-answer (read-to-end stream))))

(defun ask-page (host path &optional (method "GET"))
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (sb-sys:with-deadline (:seconds +patience+)
           (ask-over-socket socket host path method))
      (sb-bsd-sockets:socket-close socket))))
