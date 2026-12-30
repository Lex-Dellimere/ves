;;;; The registers of the core that a program reaches at 0xE0000000.

(defpackage :core-registers
  (:use :cl :words :core-state :core-ticker)
  (:export #:read-core-register #:write-core-register #:write-core-byte))

(in-package :core-registers)

(defconstant +trace-control+ #xE0001000)
(defconstant +cycle-counter+ #xE0001004)
(defconstant +first-register+ #xE000E000)
(defparameter *handler-bits* '((3 . 2) (11 . 7) (12 . 8) (14 . 10) (15 . 11)))

(defun gather-bits (first is-set)
  "A word with a bit for each of 32 exceptions that is-set holds for."
  (loop for place from 0 below 32
        when (funcall is-set (+ first place))
          sum (ash 1 place)))

(defun find-first-line (offset)
  "The number of the first exception that a register with one bit for each of them holds."
  (+ 16 (* 8 (logand offset #x3F))))

(defun gather-active-handlers (active)
  (loop for (number . place) in *handler-bits*
        when (member number active)
          sum (ash 1 place)))

(defun read-priorities (exceptions first)
  (loop for index from 0 below 4
        sum (ash (aref (exceptions-priorities exceptions) (+ first index)) (* index 8))))

(defun write-priorities (exceptions first value)
  (dotimes (index 4)
    (setf (aref (exceptions-priorities exceptions) (+ first index))
          (logand (ldb (byte 8 (* index 8)) value) #xF0))))

(defun read-state-of-exceptions (core)
  "The register ICSR."
  (let* ((exceptions (core-exceptions core))
         (active (exceptions-active exceptions))
         (pending (exceptions-pending exceptions)))
    (logior (current-exception core)
            (ash (reduce #'max pending :initial-value 0) 12)
            (if (member 15 pending) (ash 1 26) 0)
            (if (member 14 pending) (ash 1 28) 0)
            (if (= (length active) 1) (ash 1 11) 0))))

(defun write-state-of-exceptions (exceptions value)
  (loop for (place number is-raised) in '((31 2 t) (28 14 t) (27 14 nil) (26 15 t) (25 15 nil))
        when (logbitp place value)
          do (set-pending exceptions number is-raised)))

(defun set-pending (exceptions number is-pending)
  (if is-pending
      (pushnew number (exceptions-pending exceptions))
      (setf (exceptions-pending exceptions) (remove number (exceptions-pending exceptions)))))

(defun set-enabled (exceptions number is-enabled)
  (setf (aref (exceptions-enabled exceptions) number) (if is-enabled 1 0)))

(defun change-lines (exceptions offset value change is-set)
  "Calls change for the exception of each bit that is 1 in a value."
  (let ((first (find-first-line offset)))
    (dotimes (place 32)
      (when (logbitp place value)
        (funcall change exceptions (+ first place) is-set)))))

(defun read-lines (exceptions offset)
  "The registers of the interrupt controller with one bit for each line."
  (let ((first (find-first-line offset)))
    (cond ((< offset #x200)
           (gather-bits first (lambda (number)
                                (= 1 (aref (exceptions-enabled exceptions) number)))))
          ((< offset #x300)
           (gather-bits first (lambda (number)
                                (member number (exceptions-pending exceptions)))))
          (t
           (gather-bits first (lambda (number)
                                (member number (exceptions-active exceptions))))))))

(defun write-lines (core offset value)
  (let ((exceptions (core-exceptions core))
        (is-set (not (logbitp 7 offset))))
    (cond ((< offset #x200) (change-lines exceptions offset value #'set-enabled is-set))
          (t (change-lines exceptions offset value #'set-pending is-set)))

    (when (and (>= offset #x200) (not is-set))
      (funcall (bus-refresh-lines (core-bus core))))))

(defun is-line-offset (offset)
  "Whether a register sets, clears or tells which lines are enabled, pending or active."
  (or (<= #x100 offset #x13F)
      (<= #x180 offset #x1BF)
      (<= #x200 offset #x23F)
      (<= #x280 offset #x2BF)
      (<= #x300 offset #x33F)))

(defun find-priority-place (offset)
  "The number of the exception whose priority stands at an offset, or NIL."
  (cond ((<= #x400 offset #x5EF) (+ 16 (- offset #x400)))
        ((<= #xD18 offset #xD23) (+ 4 (- offset #xD18)))
        (t nil)))

(defun read-ticker-control (core)
  (let ((flag (take-ticker-flag core)))
    (logior (ticker-control (core-ticker core)) (ash flag 16))))

(defun read-control-register (core offset address)
  (let ((controls (core-controls core))
        (record (core-record core))
        (float-unit (core-float-unit core)))
    (case offset
      (#x010 (read-ticker-control core))
      (#x014 (ticker-reload (core-ticker core)))
      (#x018 (read-ticker core))
      (#xD00 (if (core-is-v8 core) #x411FD210 #x410FC241))
      (#xD04 (read-state-of-exceptions core))
      (#xD08 (controls-vectors controls))
      (#xD0C #xFA050000)
      (#xD10 (controls-system controls))
      (#xD14 #x200)
      (#xD24 (logior (controls-handlers controls)
                     (gather-active-handlers (exceptions-active (core-exceptions core)))))
      (#xD28 (record-status record))
      (#xD2C (record-hard-status record))
      ((#xD34 #xD38) (record-bus-address record))
      (#xD88 (float-unit-access float-unit))
      (#xDF0 0)
      (#xDFC (controls-debug controls))
      (#xF34 (float-unit-context float-unit))
      (t (stop-run "a read of the core register ~A, which the simulator does not hold"
                   (write-hex address))))))

(defun read-core-register (core address)
  (let* ((offset (- address +first-register+))
         (first-priority (find-priority-place offset)))
    (cond ((= address +cycle-counter+) (ldb (byte 32 0) (core-cycles core)))
          ((= address +trace-control+) #x40000001)
          ((is-line-offset offset) (read-lines (core-exceptions core) offset))
          (first-priority (read-priorities (core-exceptions core) first-priority))
          (t (read-control-register core offset address)))))

(defun write-vectors (controls value)
  (unless (zerop (ldb (byte 7 0) value))
    (stop-run "the vector table at ~A does not stand on a multiple of 128" (write-hex value)))

  (setf (controls-vectors controls) value))

(defun check-reset (value)
  (when (and (= (ash value -16) #x05FA) (logbitp 2 value))
    (stop-run "the program reset the core")))

(defun write-control-register (core offset address value)
  (let ((controls (core-controls core))
        (record (core-record core))
        (float-unit (core-float-unit core)))
    (case offset
      (#x010 (control-ticker core value))
      (#x014 (reload-ticker core value))
      (#x018 (clear-ticker core))
      (#xD04 (write-state-of-exceptions (core-exceptions core) value))
      (#xD08 (write-vectors controls value))
      (#xD0C (check-reset value))
      (#xD10 (setf (controls-system controls) value))
      (#xD14 nil)
      (#xD24 (setf (controls-handlers controls) value))
      (#xD28 (setf (record-status record) (logandc2 (record-status record) value)))
      (#xD2C (setf (record-hard-status record) (logandc2 (record-hard-status record) value)))
      (#xD88 (setf (float-unit-access float-unit) value))
      (#xDFC (setf (controls-debug controls) value))
      (#xF34 (setf (float-unit-context float-unit) value))
      (t (stop-run "a write to the core register ~A, which the simulator does not hold"
                   (write-hex address))))))

(defun is-active-lines (offset)
  (<= #x300 offset #x33F))

(defun write-core-register (core address value)
  (let* ((offset (- address +first-register+))
         (first-priority (find-priority-place offset)))
    (cond ((or (= address +trace-control+) (= address +cycle-counter+)) nil)
          ((and (is-line-offset offset) (not (is-active-lines offset)))
           (write-lines core offset value))
          (first-priority (write-priorities (core-exceptions core) first-priority value))
          (t (write-control-register core offset address value)))))

(defun write-core-byte (core address value)
  (let ((place (find-priority-place (- address +first-register+))))
    (unless place
      (stop-run "a byte written to the core register ~A" (write-hex address)))

    (setf (aref (exceptions-priorities (core-exceptions core)) place)
          (logand value #xF0))))
