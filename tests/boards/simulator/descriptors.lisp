;;;; Files of this computer whose reads never wait: a terminal line and a network interface.

(defpackage :descriptors
  (:use :cl :octets)
  (:export #:read-waiting #:write-fully #:open-raw-line #:open-interface))

(in-package :descriptors)

(defun is-not-ready (problem)
  (= (sb-posix:syscall-errno problem) sb-posix:eagain))

(defun read-waiting (descriptor most)
  "At most so many of the bytes that wait, or NIL when none do."
  (let ((buffer (make-octets most)))
    (handler-case
        (sb-sys:with-pinned-objects (buffer)
          (let ((count (sb-posix:read descriptor (sb-sys:vector-sap buffer) most)))
            (and (plusp count)
                 (subseq buffer 0 count))))
      (sb-posix:syscall-error (problem)
        (unless (is-not-ready problem)
          (error problem))))))

(defun write-some (descriptor data start)
  "Gives how many bytes went out, which is 0 when there is no room."
  (handler-case
      (sb-sys:with-pinned-objects (data)
        (sb-posix:write descriptor
                        (sb-sys:sap+ (sb-sys:vector-sap data) start)
                        (- (length data) start)))
    (sb-posix:syscall-error (problem)
      (if (is-not-ready problem)
          0
          (error problem)))))

(defun write-fully (descriptor data)
  (loop with start = 0
        while (< start (length data))
        do (let ((count (write-some descriptor data start)))
             (when (zerop count)
               (sleep 0.001))

             (incf start count))))

(defun stop-waiting (descriptor)
  (sb-posix:fcntl descriptor
                  sb-posix:f-setfl
                  (logior (sb-posix:fcntl descriptor sb-posix:f-getfl) sb-posix:o-nonblock)))

;;; A terminal line

(defun open-line ()
  "The near and the far end of a new line."
  (sb-alien:with-alien ((near sb-alien:int)
                        (far sb-alien:int))
    (let ((result (sb-alien:alien-funcall
                   (sb-alien:extern-alien "openpty"
                                          (function sb-alien:int
                                                    (* sb-alien:int)
                                                    (* sb-alien:int)
                                                    sb-alien:unsigned-long
                                                    sb-alien:unsigned-long
                                                    sb-alien:unsigned-long))
                   (sb-alien:addr near)
                   (sb-alien:addr far)
                   0
                   0
                   0)))
      (unless (zerop result)
        (error "this computer gives no terminal line"))

      (values near far))))

(defun make-raw (descriptor)
  "Passes bytes on as they are. A read gives what waits, and nothing when nothing does."
  (let ((settings (sb-posix:tcgetattr descriptor)))
    (setf (sb-posix:termios-iflag settings) 0)
    (setf (sb-posix:termios-oflag settings) 0)
    (setf (sb-posix:termios-lflag settings) 0)
    (setf (sb-posix:termios-cflag settings)
          (logior (logandc2 (sb-posix:termios-cflag settings) sb-posix:parenb) sb-posix:cs8))
    (setf (aref (sb-posix:termios-cc settings) sb-posix:vmin) 0)
    (setf (aref (sb-posix:termios-cc settings) sb-posix:vtime) 0)
    (sb-posix:tcsetattr descriptor sb-posix:tcsanow settings)))

(defun open-raw-line ()
  "The near and the far end of a line that changes no byte."
  (multiple-value-bind (near far) (open-line)
    (make-raw far)
    (stop-waiting near)
    (values near far)))

;;; A network interface

(defconstant +set-interface+ #x400454CA "TUNSETIFF of Linux.")
(defconstant +frames-without-front+ #x1002 "IFF_TAP and IFF_NO_PI.")
(defconstant +name-size+ 16)
(defconstant +request-size+ 40)

(defun fill-request (request name)
  "Writes the name of an interface and its flags as Linux reads them."
  (dotimes (index +request-size+)
    (setf (sb-alien:deref request index) 0))

  (loop for letter across name
        for index from 0
        do (setf (sb-alien:deref request index) (char-code letter)))

  (setf (sb-alien:deref request +name-size+) (ldb (byte 8 0) +frames-without-front+))
  (setf (sb-alien:deref request (1+ +name-size+)) (ldb (byte 8 8) +frames-without-front+)))

(defun open-interface (name)
  "Makes a network interface whose frames this process reads and writes."
  (let ((descriptor (sb-posix:open "/dev/net/tun" (logior sb-posix:o-rdwr sb-posix:o-nonblock)))
        (request (sb-alien:make-alien sb-alien:unsigned-char +request-size+)))
    (unwind-protect
         (progn
           (fill-request request name)
           (sb-posix:ioctl descriptor +set-interface+ request))
      (sb-alien:free-alien request))

    descriptor))
