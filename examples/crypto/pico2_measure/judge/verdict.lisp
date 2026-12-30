;;;; Judges all that a board has sent.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :board-log (merge-pathnames "board_log.lisp" *load-truename*))
(require :times (merge-pathnames "times.lisp" *load-truename*))
(require :raw-noise (merge-pathnames "raw_noise.lisp" *load-truename*))

(defpackage :verdict
  (:use :cl :board-log :times :raw-noise)
  (:export #:judge-log))

(in-package :verdict)

(defun judge-unit (log)
  "Whether the program came to its end, and the hash unit gave the digest of the software."
  (format t (if (board-log-has-agreed log)
                "~%good: the hash unit gives the same digest as the software~%"
                "~%LOOK: the hash unit gave no digest or a wrong one~%"))

  (unless (board-log-has-ended log)
    (format t "LOOK: the board went away before the end~%"))

  (and (board-log-has-agreed log) (board-log-has-ended log)))

(defun judge-log (log)
  "Prints what the times, the noise and the hash unit are like, and gives whether each is good."
  (mapcar (lambda (judge)
            (and (funcall judge log) t))
          (list #'judge-times #'judge-noise #'judge-unit)))

(provide :verdict)
