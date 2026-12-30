;;;; A part of the World kept in a name, changed, and read after other statements.

(defpackage :changes-holding
  (:use :cl :ves-base/seeded-random :more-random :routines :changes-model :changes-operations
        :changes-statements :changes-places)
  (:export #:write-holding))

(in-package :changes-holding)

(defstruct part
  "A part of the World that a name can keep. The work of keep gives a copy of it, and weigh
gives the number that the text of read gives, from such a copy."
  shown
  keep
  read
  weigh)

(defstruct change
  "A line that changes the copy in the name, and the work on the copy that does the same."
  line
  work)

(defun write-window-part (writer name)
  (let ((window (write-window writer)))
    (make-part :shown (expression-text window)
               :keep (lambda (state) (clone-window (work-out window state)))
               :read (format nil "weigh(~a)" name)
               :weigh #'weigh-window)))

(defun write-buffer-part (name)
  (make-part :shown "world.buffer"
             :keep (lambda (state) (clone-buffer (world-buffer (state-world state))))
             :read (format nil "(~a.used as u64 +% ~a.bytes[2] as u64 +% ~a.last as u64)"
                           name name name)
             :weigh (lambda (held)
                      (+ (buffer-used held) (svref (buffer-bytes held) 2) (buffer-last held)))))

(defun write-slot-part (writer name)
  (let ((slot (write-slot writer)))
    (make-part :shown (expression-text slot)
               :keep (lambda (state) (read-slot slot state))
               :read (format nil "weigh_slot(~a)" name)
               :weigh #'weigh-variant)))

(defun write-group-part (writer name)
  (let ((group (write-group writer)))
    (make-part :shown (expression-text group)
               :keep (lambda (state) (clone-group (work-out group state)))
               :read (format nil "weigh_group(~a)" name)
               :weigh #'weigh-group)))

(defun write-number-part (writer name)
  (let ((window (write-window writer)))
    (make-part :shown (format nil "~a.high" (expression-text window))
               :keep (lambda (state) (window-high (work-out window state)))
               :read (format nil "(~a as u64)" name)
               :weigh #'identity)))

(defun write-part (writer name kind)
  (cond
    ((string= kind "window") (write-window-part writer name))
    ((string= kind "buffer") (write-buffer-part name))
    ((string= kind "slot") (write-slot-part writer name))
    ((string= kind "group") (write-group-part writer name))
    (t (write-number-part writer name))))

(defun choose-change (writer name kind)
  "Only a window and a buffer may change in their name, in two of five programs."
  (cond
    ((and (string= kind "window") (is-chosen (writer-source writer) 0.4d0))
     (make-change :line (format nil "grow(~a, 5)" name)
                  :work (lambda (held) (grow-window held 5))))
    ((and (string= kind "buffer") (is-chosen (writer-source writer) 0.4d0))
     (make-change :line (format nil "push(~a, 200)" name)
                  :work (lambda (held) (push-value held 200))))))

(defun print-holding-head (name part change)
  (if change
      (format nil "var ~a = ~a~%~a" name (part-shown part) (change-line change))
      (format nil "~a = ~a" name (part-shown part))))

(defun follow-holding (state name part change shelf)
  (hold-value state name (funcall (part-keep part) state))

  (when change
    (funcall (change-work change) (read-held state name)))

  (run-shelf shelf state)
  (add-to-total state (funcall (part-weigh part) (read-held state name))))

(defun write-holding (writer depth)
  "A part of the world kept in a name, changed, and both read."
  (declare (ignore depth))
  (let* ((name (make-name writer "held"))
         (kind (pick writer '("window" "window" "buffer" "slot" "group" "number")))
         (shelf (write-shelf writer (draw-inclusive (writer-source writer) 1 3) 0))
         (part (write-part writer name kind))
         (change (choose-change writer name kind)))
    (make-statement
     :parts (list (print-holding-head name part change)
                  (make-nested :depth 0 :shelf shelf)
                  (format nil "world.total = world.total +% ~a" (part-read part)))
     :work (lambda (state) (follow-holding state name part change shelf)))))
