;;;; What Linux tells in /proc about the processes that run.

(defpackage :processes
  (:use :cl :ves-base)
  (:import-from :ves-base/folders #:list-names)
  (:export #:is-alive #:send-signal #:list-children))

(in-package :processes)

(defun read-process-file (process name)
  "The text of a file on the process, or NIL when it has ended."
  (ignore-errors (decode-text (read-bytes (format nil "/proc/~D/~A" process name)))))

(defun read-state (process)
  "The words behind the name in the file stat: the state, the parent and so on."
  (let ((line (read-process-file process "stat")))
    (when line
      (split-words (subseq line (1+ (position #\) line :from-end t)))))))

(defun is-alive (process)
  "Whether it runs. One that has ended and waits for its parent does not."
  (let ((state (read-state process)))
    (and state
         (string/= (first state) "Z"))))

(defun send-signal (process signal)
  "Whether somebody got it."
  (handler-case (progn
                  (sb-posix:kill process signal)
                  t)
    (sb-posix:syscall-error ()
      nil)))

(defun list-children (parent)
  "The processes that it started, also those that have ended and wait for it."
  (loop for thread in (ignore-errors (list-names (format nil "/proc/~D/task" parent)))
        for line = (read-process-file parent (format nil "task/~A/children" thread))
        append (mapcar #'parse-integer (split-words (or line "")))))
