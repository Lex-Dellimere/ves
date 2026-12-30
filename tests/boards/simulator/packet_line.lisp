;;;; The packets of GDB's remote protocol over a socket of this computer.

(defpackage :packet-line
  (:use :cl :octets)
  (:export #:line-ended #:packet-line #:open-packet-line #:is-line-acknowledging
           #:read-packet #:send-packet #:take-interrupt #:encode-hex #:decode-hex-digits))

(in-package :packet-line)

(defconstant +interrupt+ 3 "The byte by which a debugger asks a running program to stop.")
(defconstant +most+ 65536)

(define-condition line-ended (error)
  ()
  (:report "the debugger has left"))

(defstruct packet-line
  "Held keeps the bytes that no packet has used yet."
  (socket nil)
  (held (make-octets 0) :type octets)
  (is-acknowledging t :type boolean))

(defun (setf is-line-acknowledging) (value line)
  (setf (packet-line-is-acknowledging line) value))

;;; The socket

(defun is-port (place)
  (and (plusp (length place))
       (every #'digit-char-p place)))

(defun open-listener (place)
  "Listens at the path of a socket or at a port of this computer, 0 for any."
  (let ((listener (if (is-port place)
                      (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)
                      (make-instance 'sb-bsd-sockets:local-socket :type :stream))))
    (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)

    (if (is-port place)
        (sb-bsd-sockets:socket-bind listener #(127 0 0 1) (parse-integer place))
        (sb-bsd-sockets:socket-bind listener place))

    (sb-bsd-sockets:socket-listen listener 1)
    listener))

(defun describe-listener (listener place)
  (if (is-port place)
      (multiple-value-bind (address port) (sb-bsd-sockets:socket-name listener)
        (declare (ignore address))
        (princ-to-string port))
      place))

(defun has-input (socket seconds)
  "Whether bytes or a caller wait at a socket. NIL for the seconds waits for as long as it takes."
  (sb-sys:wait-until-fd-usable (sb-bsd-sockets:socket-file-descriptor socket) :input seconds nil))

(defun wait-for-debugger (listener)
  "The line of the first debugger. Ends when the caller of this server is gone."
  (loop with caller = (sb-posix:getppid)
        until (has-input listener 1)
        do (unless (= (sb-posix:getppid) caller)
             (error 'line-ended)))

  (sb-bsd-sockets:socket-accept listener))

(defun open-packet-line (place announce)
  "Waits at a place for one debugger. Announce gets the words that say where."
  (let ((listener (open-listener place)))
    (funcall announce (describe-listener listener place))
    (make-packet-line :socket (wait-for-debugger listener))))

;;; Bytes

(defun take-input (line)
  "Adds the bytes that wait to those held. No bytes say that the debugger has left."
  (let ((buffer (make-octets +most+)))
    (multiple-value-bind (data count)
        (sb-bsd-sockets:socket-receive (packet-line-socket line) buffer +most+
                                       :element-type '(unsigned-byte 8))
      (declare (ignore data))

      (when (or (null count) (zerop count))
        (error 'line-ended))

      (setf (packet-line-held line)
            (concatenate 'octets (packet-line-held line) (subseq buffer 0 count))))))

(defun send-octets (line data)
  (handler-case (loop with start = 0
                      while (< start (length data))
                      do (incf start (sb-bsd-sockets:socket-send (packet-line-socket line)
                                                                 (subseq data start)
                                                                 nil
                                                                 :nosignal t)))
    (sb-bsd-sockets:socket-error ()
      (error 'line-ended))))

(defun take-interrupt (line)
  "Whether the debugger has asked the running program to stop. It does not wait."
  (when (has-input (packet-line-socket line) 0)
    (take-input line))

  (when (find +interrupt+ (packet-line-held line))
    (setf (packet-line-held line) (remove +interrupt+ (packet-line-held line)))
    t))

;;; Packets, which are $BODY#SUM with two digits for the sum

(defun find-packet (held)
  "The places of $ and # around the first whole packet, or NIL."
  (let* ((start (position (char-code #\$) held))
         (end (and start (position (char-code #\#) held :start start))))
    (when (and end (>= (length held) (+ end 3)))
      (values start end))))

(defun read-packet (line)
  "Waits for a packet and gives its text."
  (loop
    (let ((held (packet-line-held line)))
      (multiple-value-bind (start end) (find-packet held)
        (when start
          (setf (packet-line-held line) (subseq held (+ end 3)))

          (when (packet-line-is-acknowledging line)
            (send-octets line (sb-ext:string-to-octets "+")))

          (return (sb-ext:octets-to-string held :start (1+ start) :end end
                                                :external-format :utf-8))))

      (has-input (packet-line-socket line) nil)
      (take-input line))))

(defun send-packet (line text)
  (let* ((data (sb-ext:string-to-octets text :external-format :utf-8))
         (sum (mod (reduce #'+ data) 256)))
    (send-octets line (concatenate 'octets
                                   (sb-ext:string-to-octets "$")
                                   data
                                   (sb-ext:string-to-octets (format nil "#~(~2,'0x~)" sum))))))

(defun encode-hex (data)
  (format nil "~(~{~2,'0x~}~)" (coerce data 'list)))

(defun decode-hex-digits (text)
  (let ((data (make-octets (floor (length text) 2))))
    (dotimes (index (length data) data)
      (setf (aref data index)
            (parse-integer text :start (* 2 index) :end (* 2 (1+ index)) :radix 16)))))
