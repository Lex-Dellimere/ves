;;;; Reads what a board sends over its serial port.

(require :sb-posix)

(defpackage :board-port
  (:use :cl)
  (:export #:is-port #:read-port))

(in-package :board-port)

(defconstant +block-size+ 1024)

(defun is-port (path)
  "Whether a path leads to a device in place of a file."
  (sb-posix:s-ischr (sb-posix:stat-mode (sb-posix:stat path))))

(defun turn-raw (port)
  "The bytes come as the board sends them, without an echo, and what came before is dropped."
  (let ((settings (sb-posix:tcgetattr port)))
    (setf (sb-posix:termios-iflag settings) 0)
    (setf (sb-posix:termios-oflag settings) 0)
    (setf (sb-posix:termios-lflag settings) 0)
    (setf (sb-posix:termios-cflag settings)
          (logior (logandc2 (sb-posix:termios-cflag settings)
                            (logior sb-posix:csize sb-posix:parenb))
                  sb-posix:cs8))
    (setf (aref (sb-posix:termios-cc settings) sb-posix:vmin) 1)
    (setf (aref (sb-posix:termios-cc settings) sb-posix:vtime) 0)
    (sb-posix:tcsetattr port sb-posix:tcsaflush settings)))

(defun read-next-line (stream)
  "nil when the board has gone away."
  (handler-case (read-line stream nil nil)
    (stream-error () nil)))

(defun read-lines (stream last-line note-blocks)
  (loop with size = 0
        with blocks = 0
        for line = (read-next-line stream)
        while line
        collect line
        do (incf size (1+ (length line)))

           (when (> (floor size +block-size+) blocks)
             (setf blocks (floor size +block-size+))
             (funcall note-blocks blocks))
        until (string= line last-line)))

(defun read-port (path last-line note-blocks)
  "The lines of the board until its last one, or until the board goes away. note-blocks gets the
count of KiB each time it has grown."
  (let ((port (sb-posix:open path (logior sb-posix:o-rdwr sb-posix:o-noctty))))
    (turn-raw port)

    (with-open-stream (stream (sb-sys:make-fd-stream port :input t :buffering :full
                                                          :external-format :latin-1))
      (read-lines stream last-line note-blocks))))

(provide :board-port)
