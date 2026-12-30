;;;; A window of 64 numbers that takes each one once.

(defpackage :window
  (:use :cl)
  (:export #:make-window #:start-window-at #:take-number #:window-highest))

(in-package :window)

(defconstant +width+ 64)

(defstruct (window (:constructor make-window (&optional highest seen)))
  "highest is nil before the first number."
  highest seen)

(defun start-window-at (number)
  "A window that takes no number up to the given one."
  (make-window number
               (loop for older from (max 0 (- number +width+)) to number
                     collect older)))

(defun is-new (window number)
  (let ((highest (window-highest window)))
    (or (null highest)
        (> number highest)
        (and (< (- highest number) +width+)
             (not (member number (window-seen window)))))))

(defun take-number (window number)
  "Whether the number is new. The window remembers it."
  (when (is-new window number)
    (push number (window-seen window))
    (setf (window-highest window) (max number (or (window-highest window) 0)))

    t))

(provide :window)
