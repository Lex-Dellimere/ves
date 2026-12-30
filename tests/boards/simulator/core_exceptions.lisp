;;;; How the core takes exceptions and faults, and how it comes back from them.

(defpackage :core-exceptions
  (:use :cl :words :core-state)
  (:export #:is-ready #:read-running-level #:find-next-exception
           #:take-exception #:take-fault #:branch-to #:write-register))

(in-package :core-exceptions)

(defconstant +frame-size+ #x20)
(defconstant +float-frame-size+ #x68)
(defparameter *saved-registers* '(0 1 2 3 12 14))

(defun read-level (exceptions number)
  (case number
    (2 -2)
    (3 -1)
    (t (aref (exceptions-priorities exceptions) number))))

(defun read-running-level (core)
  "The urgency of what runs. A lower number is more urgent."
  (let* ((exceptions (core-exceptions core))
         (masks (core-masks core))
         (level (reduce #'min (exceptions-active exceptions)
                        :key (lambda (number) (read-level exceptions number))
                        :initial-value 256)))
    (min level
         (if (zerop (masks-basepri masks)) 256 (masks-basepri masks))
         (if (zerop (masks-primask masks)) 256 0)
         (if (zerop (masks-faultmask masks)) 256 -1))))

(defun is-ready (exceptions number)
  (or (< number 16)
      (= 1 (aref (exceptions-enabled exceptions) number))))

(defun is-before (exceptions one two)
  (let ((level (read-level exceptions one))
        (other-level (read-level exceptions two)))
    (or (< level other-level)
        (and (= level other-level) (< one two)))))

(defun find-best (exceptions)
  (let ((best nil))
    (dolist (number (exceptions-pending exceptions) best)
      (when (and (is-ready exceptions number)
                 (or (null best) (is-before exceptions number best)))
        (setf best number)))))

(defun find-next-exception (core)
  "The number of the pending exception that may interrupt what runs, or NIL."
  (let* ((exceptions (core-exceptions core))
         (best (find-best exceptions)))
    (when (and best (< (read-level exceptions best) (read-running-level core)))
      best)))

;;; The frame on the stack

(defun has-float-frame (core)
  (and (logbitp 2 (core-control core))
       (logbitp 31 (float-unit-context (core-float-unit core)))))

(defun make-room (core before size)
  "The start of a frame below the stack pointer."
  (let ((start (to-word (logandc2 (- before size) 7))))
    (when (< start (core-stack-limit core))
      (let ((record (core-record core)))
        (setf (record-status record) (logior (record-status record) +stack-over+))
        (stop-run "the stack ran below its limit while the core saved a frame")))

    start))

(defun write-floats (core start)
  (dotimes (index 16)
    (write-memory core (+ start 32 (* index 4)) 4 (single core index)))

  (write-memory core (+ start 96) 4 (float-unit-status (core-float-unit core))))

(defun read-floats (core start)
  (dotimes (index 16)
    (setf (single core index) (read-memory core (+ start 32 (* index 4)) 4)))

  (setf (float-unit-status (core-float-unit core)) (read-memory core (+ start 96) 4)))

(defun set-float-use (core is-used)
  (setf (ldb (byte 1 2) (core-control core)) (if is-used 1 0)))

(defun push-frame (core return-address)
  (let* ((has-float (has-float-frame core))
         (size (if has-float +float-frame-size+ +frame-size+))
         (before (register core 13))
         (start (make-room core before size))
         (filler (ldb (byte 1 2) (- before size))))
    (setf (register core 13) start)
    (write-memory core (+ start 28) 4 (logior (read-flags core) (ash filler 9)))

    (loop for number in *saved-registers*
          for place from start by 4
          do (write-memory core place 4 (register core number)))

    (write-memory core (+ start 24) 4 return-address)

    (when has-float
      (write-floats core start))

    (setf (register core 14)
          (logior #xFFFFFFE1
                  (if has-float 0 #x10)
                  (if (exceptions-active (core-exceptions core)) 0 8)))
    (set-float-use core nil)))

(defun take-exception (core number return-address)
  (push-frame core return-address)

  (let ((exceptions (core-exceptions core)))
    (push number (exceptions-active exceptions))
    (setf (exceptions-pending exceptions) (remove number (exceptions-pending exceptions))))

  (setf (flags-block-state (core-flags core)) 0)
  (setf (core-monitor core) nil)

  (let* ((vectors (controls-vectors (core-controls core)))
         (target (read-memory core (+ vectors (* number 4)) 4)))
    (unless (logbitp 0 target)
      (stop-run "the vector of exception ~D holds ~A, which is no Thumb code"
                number (write-hex target)))

    (setf (register core 15) (logandc2 target 1))))

;;; The way back

(defun check-return (core link)
  (let ((active (exceptions-active (core-exceptions core))))
    (when (or (/= (logand link #xFFFFFF80) #xFFFFFF80) (null active))
      (raise-fault +bad-return+ nil "a return to ~A" (write-hex link)))

    (when (and (core-is-v8 core) (not (logbitp 6 link)))
      (raise-fault +bad-return+ nil "a return to ~A names the Non-secure stack" (write-hex link)))

    (unless (eq (logbitp 3 link) (null (rest active)))
      (raise-fault +bad-return+ nil "a return to ~A names the wrong mode" (write-hex link)))))

(defun pull-registers (core start)
  (loop for number in *saved-registers*
        for place from start by 4
        do (setf (register core number) (read-memory core place 4)))

  (setf (register core 15) (logandc2 (read-memory core (+ start 24) 4) 1)))

(defun return-below (core below link)
  "Goes on with the exception that the frame names, or with none when it is 0."
  (let* ((exceptions (core-exceptions core))
         (active (exceptions-active exceptions))
         (is-plain (zerop below)))
    (when (or (not (eq is-plain (logbitp 3 link)))
              (not (or is-plain (member below active))))
      (raise-fault +bad-return+ nil "a frame of exception ~D, which is not active" below))

    (unless is-plain
      (setf (exceptions-active exceptions) (cons below (remove below active))))))

(defun sleep-at-the-end (core)
  "With SLEEPONEXIT the core sleeps when its last interrupt ends."
  (when (and (logbitp 1 (controls-system (core-controls core)))
             (null (exceptions-active (core-exceptions core))))
    (setf (progress-is-waiting (core-progress core)) t)))

(defun leave-exception (core link)
  (check-return core link)

  (let* ((done (pop (exceptions-active (core-exceptions core))))
         (start (register core 13))
         (has-float (not (logbitp 4 link))))
    (funcall (bus-finish-exception (core-bus core)) done)
    (pull-registers core start)

    (let ((flags (read-memory core (+ start 28) 4)))
      (when has-float
        (read-floats core start))

      (set-float-use core has-float)

      (unless (= done 2)
        (setf (masks-faultmask (core-masks core)) 0))

      (setf (register core 13)
            (to-word (+ start
                        (if has-float +float-frame-size+ +frame-size+)
                        (if (logbitp 9 flags) 4 0))))
      (write-flags (core-flags core) flags)
      (return-below core (ldb (byte 9 0) flags) link)
      (sleep-at-the-end core))))

(defun branch-to (core target)
  "Goes to an address whose lowest bit says Thumb, or returns from an exception."
  (declare (type word target))

  (cond ((and (>= target #xFF000000) (exceptions-active (core-exceptions core)))
         (leave-exception core target))
        ((logbitp 0 target)
         (setf (register core 15) (logandc2 target 1)))
        (t
         (raise-fault +bad-state+ nil "a jump to ~A, which is no Thumb code" (write-hex target)))))

(declaim (inline write-register))

(defun write-register (core number value)
  "Stores a value in a register. A value for register 15 is a jump."
  (declare (type word value)
           (type (mod 16) number))

  (case number
    (15 (branch-to core value))
    (13 (setf (register core 13) (logandc2 value 3)))
    (t (setf (register core number) value))))

;;; Faults

(defun name-fault (fault)
  (if (string= (fault-text fault) "")
      (write-hex (fault-status fault))
      (fault-text fault)))

(defun record-fault (record fault)
  (setf (record-status record) (logior (record-status record) (fault-status fault)))

  (when (fault-address fault)
    (setf (record-bus-address record) (fault-address fault))
    (setf (record-status record) (logior (record-status record) (ash 1 15)))))

(defun take-fault (core fault address)
  "Takes a fault of the instruction at an address as exception 3."
  (let ((record (core-record core)))
    (record-fault record fault)

    (when (<= (read-running-level core) -1)
      (stop-run "lockup at ~A: ~A inside a fault" (write-hex address) (name-fault fault)))

    (setf (record-hard-status record) (logior (record-hard-status record) (ash 1 30)))
    (note-text core "fault at ~A: ~A" (write-hex address) (name-fault fault))
    (take-exception core 3 address)))
