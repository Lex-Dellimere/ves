;;;; Statements that change windows, groups and the buffer, through calls and field by field.

(defpackage :changes-calls
  (:use :cl :routines :changes-model :changes-operations :changes-statements :changes-places)
  (:import-from :ves-base/seeded-random #:draw-below)
  (:export #:write-window-call #:write-field-change #:write-window-copy #:write-group-call
           #:write-buffer-call))

(in-package :changes-calls)

(defparameter *window-calls*
  '(("grow" . grow-window) ("sink" . sink-window) ("close" . close-window)
    ("rebuild" . rebuild-window) ("creep" . creep-window) ("creep" . creep-window)))

(defparameter *buffer-calls*
  '(("push" . push-value) ("span" . span-buffer) ("fill" . fill-buffer)))

(defun write-window-call (writer depth)
  (declare (ignore depth))
  (let* ((window (write-window writer))
         (call (pick writer *window-calls*))
         (by (write-number writer)))
    (make-simple-statement
     (lambda (state)
       (let ((amount (work-out by state)))
         (funcall (cdr call) (work-out window state) amount)))
     "~a(~a, ~a)" (car call) (expression-text window) (expression-text by))))

(defun write-high-change (window by)
  (make-simple-statement
   (lambda (state)
     (let ((target (work-out window state)))
       (setf (window-high target)
             (add-capped (window-high target) (mod (work-out by state) 50)))))
   "~a.high = ~a.high +| wrap(~a % 50, u32)"
   (expression-text window) (expression-text window) (expression-text by)))

(defun write-low-change (window by)
  (make-simple-statement
   (lambda (state)
     (let ((target (work-out window state)))
       (setf (window-low target)
             (min (window-high target) (mod (work-out by state) *word*)))))
   "~a.low = min([~a.high, wrap(~a, u32)])"
   (expression-text window) (expression-text window) (expression-text by)))

(defun write-both-change (window)
  (let ((shown (expression-text window)))
    (make-simple-statement
     (lambda (state)
       (let ((target (work-out window state)))
         (setf (window-low target) (floor (window-low target) 2))
         (setf (window-high target) (add-capped (window-high target) (window-low target)))))
     "~a.low = ~a.low / 2~%~a.high = ~a.high +| ~a.low"
     shown shown shown shown shown)))

(defun write-widening (writer window)
  (let ((source (write-window writer)))
    (make-simple-statement
     (lambda (state)
       (let ((value (widen-window (work-out source state))))
         (replace-window (work-out window state) value)))
     "~a = widened(~a)" (expression-text window) (expression-text source))))

(defun write-field-change (writer depth)
  "A field of a ruled record changed in place, without a call."
  (declare (ignore depth))
  (let* ((window (write-window writer))
         (by (write-number writer))
         (way (pick writer '("high" "low" "both" "widen"))))
    (cond
      ((string= way "high") (write-high-change window by))
      ((string= way "low") (write-low-change window by))
      ((string= way "both") (write-both-change window))
      (t (write-widening writer window)))))

(defun write-window-copy (writer depth)
  (declare (ignore depth))
  (let* ((target (write-window writer))
         (source (write-window writer)))
    (make-simple-statement
     (lambda (state)
       (let ((value (clone-window (work-out source state))))
         (replace-window (work-out target state) value)))
     "~a = ~a" (expression-text target) (expression-text source))))

(defun write-sweep (writer group)
  (let ((by (write-number writer)))
    (make-simple-statement
     (lambda (state)
       (let ((amount (work-out by state)))
         (sweep-group (work-out group state) amount)))
     "sweep(~a, ~a)" (expression-text group) (expression-text by))))

(defun write-group-call (writer depth)
  (declare (ignore depth))
  (let ((group (write-group writer))
        (roll (draw-below (writer-source writer) 3)))
    (case roll
      (0 (make-simple-statement
          (lambda (state) (widest-group (work-out group state)))
          "widest(~a)" (expression-text group)))
      (1 (make-simple-statement
          (lambda (state) (renew-group (work-out group state)))
          "renewed(~a)" (expression-text group)))
      (t (write-sweep writer group)))))

(defun write-buffer-call (writer depth)
  (declare (ignore depth))
  (let* ((call (pick writer *buffer-calls*))
         (by (write-number writer)))
    (make-simple-statement
     (lambda (state)
       (funcall (cdr call) (world-buffer (state-world state)) (work-out by state)))
     "~a(world.buffer, ~a)" (car call) (expression-text by))))
