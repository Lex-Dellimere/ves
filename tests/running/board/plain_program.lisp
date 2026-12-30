;;;; A program on the played board that only writes some lines and keeps what comes.

(defpackage :plain-program
  (:use :cl :ves-base :serial-ports :played-board)
  (:shadowing-import-from :played-board #:show-port)
  (:export #:make-plain-board))

(in-package :plain-program)

(defparameter *lines* '("hello from the Pico 2" "running for 1 s"))

(defstruct program
  lines
  has-spoken)

(defun begin-program (board program)
  (sleep 0.4)
  (show-port board)
  (setf (program-has-spoken program) nil))

(defun leave-for-loader (board)
  (sleep 0.2)
  (take-port-away board)
  (come-back-as-drive board))

(defun speak-once (board program)
  "The program speaks when a listener has opened the port."
  (unless (program-has-spoken program)
    (setf (program-has-spoken program) t)
    (write-port (played-board-port board)
                (encode-text (format nil "~{~A~%~}" (program-lines program))))))

(defun follow-port (board program)
  (let* ((port (played-board-port board))
         (speed (read-speed port)))
    (cond ((= speed sb-posix:b1200) (leave-for-loader board))
          (t
           (when (= speed sb-posix:b115200)
             (speak-once board program))

           (keep-typed board (read-port port))))))

(defun make-plain-board (folder &key (lines *lines*))
  (let ((program (make-program :lines lines)))
    (make-played-board :folder folder
                       :start-program (lambda (board)
                                        (begin-program board program))
                       :follow-port (lambda (board)
                                      (follow-port board program)))))
