;;;; What Linux tells in /proc about the processes that run.

(defpackage :processes
  (:use :cl :ves-base)
  (:import-from :ves-base/folders #:list-names)
  (:export #:is-alive #:read-state #:send-signal #:stop-process #:list-children
           #:list-processes-below #:count-handles #:read-stack-limit))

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

(defun list-processes ()
  (loop for name in (list-names "/proc")
        when (every #'digit-char-p name)
          collect (parse-integer name)))

(defun send-signal (process signal)
  "Whether somebody got it."
  (handler-case (progn
                  (sb-posix:kill process signal)
                  t)
    (sb-posix:syscall-error ()
      nil)))

(defun stop-process (process)
  "Whether it stands. One that has just ended does not."
  (and (send-signal process sb-posix:sigstop)
       (loop for state = (first (read-state process))
             when (member state '("T" "Z" nil) :test #'equal)
               return (equal state "T"))))

(defun list-children (parent)
  "The processes that it started, also those that have ended and wait for it."
  (loop for thread in (ignore-errors (list-names (format nil "/proc/~D/task" parent)))
        for line = (read-process-file parent (format nil "task/~A/children" thread))
        append (mapcar #'parse-integer (split-words (or line "")))))

(defun list-processes-below (folder &key except)
  "Those that run and name the folder, or something in it, in their command line."
  (remove-if-not (lambda (process)
                   (let ((command (read-process-file process "cmdline")))
                     (and command
                          (contains folder command)
                          (not (eql process except))
                          (is-alive process))))
                 (list-processes)))

(defun count-handles (process)
  "How many files, pipes and sockets it holds open."
  (length (list-names (format nil "/proc/~D/fd" process))))

(defun read-stack-limit (process)
  "The bytes that its stack may take, as a text."
  (let ((line (find-if (lambda (line)
                         (starts-with "Max stack size" line))
                       (split-lines (read-process-file process "limits")))))
    (fourth (split-words line))))
