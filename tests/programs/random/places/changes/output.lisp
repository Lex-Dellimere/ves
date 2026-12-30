;;;; The lines in which a program prints its whole World.

(defpackage :changes-output
  (:use :cl :changes-model)
  (:export #:print-world))

(in-package :changes-output)

(defun print-row (stream items)
  (format stream "~{~d ~}~%" items))

(defun print-window (stream window)
  (print-row stream (list* (window-low window)
                           (window-high window)
                           (coerce (window-marks window) 'list))))

(defun print-variant (stream variant)
  (let ((payload (variant-payload variant)))
    (print-row stream (ecase (variant-tag variant)
                        (:idle (list 0))
                        (:run (cons (job-count payload) (coerce (job-tags payload) 'list)))
                        (:hold (list (window-low payload) (window-high payload)))
                        (:wait (list payload))))))

(defun print-queue (stream queue)
  (print-row stream (loop for job in queue
                          collect (job-count job)
                          collect (svref (job-tags job) 2))))

(defun print-group (stream group)
  (loop for window across (group-windows group)
        do (print-window stream window))

  (loop for variant across (group-slots group)
        do (print-variant stream variant))

  (print-queue stream (group-queue group))
  (print-window stream (group-open group)))

(defun print-buffer (stream buffer)
  (print-row stream (list* (buffer-used buffer)
                           (buffer-first buffer)
                           (buffer-last buffer)
                           (coerce (buffer-bytes buffer) 'list))))

(defun print-world (world)
  (with-output-to-string (stream)
    (print-window stream (world-main world))
    (print-buffer stream (world-buffer world))

    (loop for group across (world-groups world)
          do (print-group stream group))

    (print-variant stream (svref (world-spare world) 0))
    (print-row stream (list (world-pick world) (world-total world)))))
