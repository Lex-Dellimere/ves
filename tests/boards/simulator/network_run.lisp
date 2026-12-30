;;;; Joins the network card of a simulated Pico 2 to Linux as usb0.

(defpackage :network-run
  (:use :cl :words :octets :core-state :core-run :chip-state :usb-host :uf2-image :pico2 :options
        :descriptors :pace :network-blocks :network-host)
  (:export #:run-network))

(in-package :network-run)

(defparameter *usage*
  "join_network.lisp PROGRAM [--milliseconds N] [--pull MS] [--back MS]

PROGRAM is build/program of a project, with program.uf2 beside it. The cable is pulled and put in
again at the times given. Start it with unshare -rn.")

(defconstant +most-frame+ 2000)
(defconstant +room-for-frame+ (+ +longest-frame+ +most-padding+))

(defstruct tap
  "The interface usb0, once the cable is in."
  (descriptor nil :type (or null fixnum))
  (host nil :type (or null host))
  (pace nil :type (or null pace)))

(defun write-card-name (card)
  (format nil "~(~{~2,'0x~^:~}~)" (coerce card 'list)))

(defun open-tap (tap stream)
  "Makes the interface when the cable comes in for the first time."
  (unless (tap-descriptor tap)
    (setf (tap-descriptor tap) (open-interface "usb0"))

    (let ((name (write-card-name (host-card (tap-host tap)))))
      (uiop:run-program (list "ip" "link" "set" "usb0" "address" name))
      (uiop:run-program (list "ip" "link" "set" "usb0" "up"))
      (format stream "usb0 is there with the name ~A~%" name))))

(defun take-linux-frames (tap)
  "As many frames of Linux as one block has room for."
  (loop with room = (- +largest-block+ +front-size+)
        repeat (1- +entries+)
        while (>= room +room-for-frame+)
        for frame = (read-waiting (tap-descriptor tap) +most-frame+)
        while frame
        do (decf room (+ (length frame) +most-padding+))
        collect frame))

(defun choose-tap-pause (tap seconds)
  "Holds the board back when it runs ahead of this computer."
  (let ((now (read-host-time (tap-host tap))))
    (if (tap-pace tap)
        (keep-pace (tap-pace tap) now)
        (setf (tap-pace tap) (begin-pace now)))

    seconds))

(defun make-tap-user (tap stream)
  (make-user :begin (lambda () (open-tap tap stream))
             :take-frames (lambda () (take-linux-frames tap))
             :give-frame (lambda (frame) (write-fully (tap-descriptor tap) frame))
             :choose-pause (lambda (seconds) (choose-tap-pause tap seconds))))

(defun read-milliseconds (text)
  (/ (read-number text) 1000))

(defparameter *options*
  '(("--milliseconds" . read-milliseconds)
    ("--pull" . read-milliseconds)
    ("--back" . read-milliseconds)))

(defun run-network (words stream)
  (multiple-value-bind (options programs) (read-options words *options*)
    (unless (= (length programs) 1)
      (error 'usage-error :text *usage*))

    (let ((chip (make-pico2))
          (tap (make-tap))
          (outage (make-outage :pull-at (find-option options "--pull")
                               :back-at (find-option options "--back"))))
      (setf (tap-host tap) (connect-network-host chip (make-tap-user tap stream) outage stream))
      (setf (world-end (chip-world chip)) (find-option options "--milliseconds" 10d0))
      (load-uf2 chip (concatenate 'string (first programs) ".uf2"))
      (start-program chip)

      (handler-case (run-core (chip-core chip) +never+)
        (run-stopped (stop)
          (format stream "~%~A at ~A~%" (stop-reason stop) (write-fixed (read-seconds chip) 3))))

      (if (tap-descriptor tap) 0 1))))
