;;;; Signals for a program and everything it started.

(defpackage :ves-base/process-groups
  (:use :cl :ves-base/files :ves-base/folders :ves-base/texts)
  (:export #:signal-group #:signal-session #:has-members))

(in-package :ves-base/process-groups)

(defun signal-process (process signal)
  "Whether somebody got the signal. The signal 0 only asks."
  (handler-case (progn
                  (sb-posix:kill process signal)
                  t)
    (sb-posix:syscall-error () nil)))

(defun signal-group (leader signal)
  (signal-process (- leader) signal))

(defun read-group-and-session (process)
  "Both numbers, or NIL when the process has ended."
  (let ((line (ignore-errors (decode-text (read-bytes (format nil "/proc/~A/stat" process))))))
    (when line
      (let ((words (split-words (subseq line (1+ (position #\) line :from-end t))))))
        (values (parse-integer (third words)) (parse-integer (fourth words)))))))

(defun find-strays (leader)
  "The processes of the session that left the group of its leader."
  (loop for name in (list-names "/proc")
        when (every #'digit-char-p name)
          append (multiple-value-bind (group session) (read-group-and-session name)
                   (when (and (eql session leader) (/= group leader))
                     (list (parse-integer name))))))

(defun signal-session (leader signal)
  "Reaches the group of the leader, and programs such as timeout that make a group of their own."
  (signal-group leader signal)

  (dolist (stray (find-strays leader))
    (signal-process stray signal)))

(defun has-members (leader)
  "Whether a process of the session still runs."
  (or (signal-group leader 0)
      (and (find-strays leader) t)))
