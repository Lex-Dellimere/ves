;;;; The two UARTs of the RP2350, Arm's PL011, with their buffers of 32 bytes, and the other end of
;;;; their lines.

(defpackage :serial-port
  (:use :cl :words :octets :core-state :chip-state :chip-parts :chip-clocks :chip-pins)
  (:export #:+framing+ #:+parity+ #:+break+ #:find-form #:list-forms
           #:serial #:serial-may-lose #:serial-lost #:serial-listener
           #:find-serial #:is-receiving #:give-octets #:find-other-octet-time #:attach-serials))

(in-package :serial-port)

(defconstant +depth+ 32)
(defparameter *levels* '(4 8 16 24 28))
(defparameter *forms* '(("8N1" . #x70) ("8E1" . #x76) ("8O1" . #x72) ("8N2" . #x78)))

(defconstant +received+ #x10 "The interrupt for a buffer that has reached its level.")
(defconstant +room+ #x20 "The interrupt for a sender with room.")
(defconstant +quiet+ #x40 "The interrupt for a line that is quiet while bytes wait.")
(defconstant +overrun+ #x400)

(defconstant +framing+ #x100)
(defconstant +parity+ #x200)
(defconstant +break+ #x400)

(defstruct serial
  "Sending is the byte on the line and its end, as (byte . time). Arrivals are bytes that will come,
as (time byte errors). Quiet-at is when the line has been quiet for long enough. Listener hears of
each byte that begins, and of its end."
  (key :none :type keyword)
  (waiting '() :type list)
  (sending nil :type list)
  (received '() :type list)
  (arrivals '() :type list)
  (quiet-at nil :type moment)
  (last-errors 0 :type (unsigned-byte 3))
  (may-lose nil :type boolean)
  (lost 0 :type fixnum)
  (listener nil :type (or null function))
  (state 0 :type word)
  (divisor nil :type (or null cons)))

(defun find-serial (chip key)
  (getf (chip-serials chip) key))

(defun find-form (name)
  (cdr (assoc name *forms* :test #'string=)))

(defun list-forms ()
  (mapcar #'car *forms*))

(defun raise-state (serial bits)
  (setf (serial-state serial) (logior (serial-state serial) bits)))

(defun clear-state (serial bits)
  (setf (serial-state serial) (logandc2 (serial-state serial) bits)))

;;; Speed and form

(defun find-baud (chip serial)
  (let ((clock (read-clock chip :peripheral))
        (name (name-device chip (serial-key serial)))
        (divisor (serial-divisor serial)))
    (when (zerop clock)
      (stop-run "~A has no clock: clk_peri is off" name))

    (when (or (null divisor) (zerop (car divisor)))
      (stop-run "~A has no divider that holds" name))

    (/ clock (* 16 (+ (car divisor) (/ (cdr divisor) 64d0))))))

(defun find-other-end (chip key when)
  "What the other end sends and waits for at a time."
  (find-if (lambda (end) (<= (other-end-seconds end) when))
           (getf (world-other-ends (chip-world chip)) key)
           :from-end t))

(defun count-bits (form)
  "The bits of a byte on the line: a start bit, 8 bits, the parity and the stop bits."
  (+ 10 (ldb (byte 1 1) form) (ldb (byte 1 3) form)))

(defun find-other-octet-time (chip key when)
  "How long the other end takes for a byte that it sends at a time."
  (let ((end (find-other-end chip key when)))
    (/ (coerce (count-bits (other-end-form end)) 'double-float)
       (other-end-speed end))))

(defun read-form (chip serial)
  (held chip (serial-key serial) #x2C))

(defun find-octet-time (chip serial)
  (/ (count-bits (read-form chip serial)) (find-baud chip serial)))

(defun check-line (chip serial)
  "Both ends must agree on the speed and on the form of a byte."
  (let* ((key (serial-key serial))
         (name (name-device chip key))
         (speed (find-baud chip serial))
         (other (find-other-end chip key (read-seconds chip)))
         (form (logand (read-form chip serial) #xFE)))
    (when (> (abs (- (/ speed (other-end-speed other)) 1)) 0.02d0)
      (stop-run "~A runs at ~A baud and the other end at ~D"
                name (write-fixed speed 0) (other-end-speed other)))

    (unless (= form (other-end-form other))
      (stop-run "~A sends the form ~A and the other end waits for ~A"
                name (write-hex form) (write-hex (other-end-form other))))))

(defun find-buffer-level (chip serial)
  "The number of bytes in the receiver's buffer that raises its interrupt."
  (or (nth (ldb (byte 3 3) (held chip (serial-key serial) #x34)) *levels*)
      (stop-run "~A has a level for its buffer that is reserved"
                (name-device chip (serial-key serial)))))

;;; The sender

(defun begin-octet (chip serial octet now)
  (let ((end (+ now (find-octet-time chip serial))))
    (setf (serial-sending serial) (cons octet end))

    (when (serial-listener serial)
      (funcall (serial-listener serial) octet end))))

(defun hear-octet (chip key octet)
  (let ((listener (listeners-data (chip-listeners chip))))
    (when listener
      (funcall listener key (vector octet)))))

(defun end-octet (chip serial)
  (destructuring-bind (octet . end) (serial-sending serial)
    (let ((key (serial-key serial)))
      (append-octet (getf (history-sent (chip-history chip)) key) octet)
      (hear-octet chip key octet))

    (setf (serial-sending serial) nil)

    (when (serial-waiting serial)
      (begin-octet chip serial (pop (serial-waiting serial)) end))

    (when (<= (length (serial-waiting serial)) 4)
      (raise-state serial +room+))))

(defun is-pin-of (key pin)
  (let ((group (mod (floor pin 4) 4)))
    (eq (eq key :uart1)
        (and (member group '(1 2)) t))))

(defun find-sending-pins (chip key)
  (find-pins chip (lambda (pin function)
                    (and (is-pin-of key pin)
                         (or (and (= function 2) (= (mod pin 4) 0))
                             (and (= function 11) (= (mod pin 4) 2)))))))

(defun check-sender (chip serial)
  (let* ((key (serial-key serial))
         (name (name-device chip key)))
    (unless (= (logand (held chip key #x30) #x101) #x101)
      (stop-run "a byte is stored in ~A while its sender is off" name))

    (check-line chip serial)

    (when (every (lambda (pin) (logtest (read-pad chip pin) #x180))
                 (find-sending-pins chip key))
      (stop-run "~A sends a byte and no pin carries it" name))

    (when (>= (length (serial-waiting serial)) +depth+)
      (stop-run "~A dropped a byte: its buffer was full" name))))

(defun send-octet (chip serial octet)
  (setf (held chip (serial-key serial) 0) 0)
  (check-sender chip serial)

  (cond ((serial-sending serial) (add-item (serial-waiting serial) octet))
        (t
         (begin-octet chip serial octet (read-seconds chip))
         (ask-for-time chip (cdr (serial-sending serial)))))

  (when (> (length (serial-waiting serial)) 4)
    (clear-state serial +room+)))

;;; The receiver

(defun is-receiving (chip key)
  (= (logand (held chip key #x30) #x201) #x201))

(defun note-errors (serial errors)
  (loop for (error . bit) in '((#x100 . #x80) (#x200 . #x100) (#x400 . #x200))
        when (logtest errors error)
          do (raise-state serial bit)))

(defun lose-octet (chip serial)
  (unless (serial-may-lose serial)
    (stop-run "~A lost a byte: its buffer was full" (name-device chip (serial-key serial))))

  (raise-state serial +overrun+)
  (incf (serial-lost serial)))

(defun keep-octet (chip serial word)
  (add-item (serial-received serial) word)

  (when (= (length (serial-received serial)) (find-buffer-level chip serial))
    (raise-state serial +received+)))

(defun take-octet (chip serial arrival)
  "Takes a byte that has come in. The interrupt for the buffer comes when its level is reached, and
the one for a quiet line 32 bits after the last byte, while bytes wait."
  (destructuring-bind (at octet errors) arrival
    (note-errors serial errors)

    (if (>= (length (serial-received serial)) +depth+)
        (lose-octet chip serial)
        (keep-octet chip serial (logior octet errors)))

    (setf (serial-quiet-at serial) (+ at (/ 32 (find-baud chip serial))))))

(defun note-quiet (serial)
  (when (serial-received serial)
    (raise-state serial +quiet+)))

(defun take-arrival (chip serial)
  (let ((arrival (pop (serial-arrivals serial)))
        (quiet-at (serial-quiet-at serial)))
    (unless (is-receiving chip (serial-key serial))
      (stop-run "a byte comes while the receiver of ~A is off"
                (name-device chip (serial-key serial))))

    (when (and quiet-at (>= (first arrival) quiet-at))
      (note-quiet serial))

    (take-octet chip serial arrival)))

(defun give-octets (chip key data at &optional (errors 0))
  "Sends bytes to the chip from a time on. Errors holds framing, parity or break for damaged ones."
  (let* ((serial (find-serial chip key))
         (step (find-other-octet-time chip key at))
         (given (loop for octet across data
                      for index from 0
                      collect (list (+ at (* index step)) octet errors))))
    (setf (serial-arrivals serial)
          (stable-sort (append (serial-arrivals serial) given) #'< :key #'first))
    (ask-for-event (chip-core chip) 0)))

;;; Time

(defun find-next-event (serial)
  (let ((times (remove nil (list (cdr (serial-sending serial))
                                 (first (first (serial-arrivals serial)))
                                 (serial-quiet-at serial)))))
    (and times
         (reduce #'min times))))

(defun pass-serial (chip serial now)
  (loop while (and (serial-sending serial)
                   (>= now (- (cdr (serial-sending serial)) 1d-12)))
        do (end-octet chip serial))

  (loop while (and (serial-arrivals serial)
                   (<= (first (first (serial-arrivals serial))) now))
        do (take-arrival chip serial))

  (when (and (serial-quiet-at serial) (>= now (serial-quiet-at serial)))
    (setf (serial-quiet-at serial) nil)
    (note-quiet serial))

  (find-next-event serial))

;;; Registers

(defun read-octet (chip serial)
  (unless (serial-received serial)
    (stop-run "~A is read while no byte waits" (name-device chip (serial-key serial))))

  (let ((word (pop (serial-received serial))))
    (setf (serial-last-errors serial) (ldb (byte 3 8) word))

    (when (< (length (serial-received serial)) (find-buffer-level chip serial))
      (clear-state serial +received+))

    (unless (serial-received serial)
      (clear-state serial +quiet+))

    word))

(defun read-buffers (serial)
  "The register that tells how full the two buffers are."
  (let ((received (length (serial-received serial)))
        (waiting (length (serial-waiting serial))))
    (logior (if (serial-sending serial) #x08 0)
            (if (zerop received) #x10 0)
            (if (>= waiting +depth+) #x20 0)
            (if (>= received +depth+) #x40 0)
            (if (zerop waiting) #x80 0))))

(defun read-raised (chip serial)
  (logand (serial-state serial) (held chip (serial-key serial) #x38)))

(defun read-serial (chip serial offset)
  (case offset
    (#x00 (read-octet chip serial))
    (#x04 (logior (serial-last-errors serial)
                  (if (logtest (serial-state serial) +overrun+) 8 0)))
    (#x18 (read-buffers serial))
    (#x3C (serial-state serial))
    (#x40 (read-raised chip serial))))

(defun follow-serial (chip serial offset value)
  (let ((key (serial-key serial)))
    (case offset
      (#x00 (send-octet chip serial (ldb (byte 8 0) value)))
      (#x2C (setf (serial-divisor serial) (cons (held chip key #x24) (held chip key #x28))))
      (#x44 (clear-state serial value)))))

(defun read-requests (chip serial first-request)
  "The sender asks for DMA while it has room, and the receiver while bytes wait."
  (let ((wanted (held chip (serial-key serial) #x48))
        (has-room (< (length (serial-waiting serial)) +depth+)))
    (logior (if (and (logbitp 1 wanted) has-room) (ash 1 first-request) 0)
            (if (and (logbitp 0 wanted) (serial-received serial)) (ash 2 first-request) 0))))

(defun attach-serial (chip key line first-request)
  (let ((serial (make-serial :key key)))
    (setf (getf (chip-serials chip) key) serial)
    (add-part chip
              (make-part :key key
                         :read (lambda (offset) (read-serial chip serial offset))
                         :follow-write (lambda (offset old new value)
                                         (declare (ignore old new))
                                         (follow-serial chip serial offset value))
                         :pass-time (lambda (now) (pass-serial chip serial now))
                         :read-lines (lambda ()
                                       (if (zerop (read-raised chip serial)) 0 (ash 1 line)))
                         :read-requests (lambda ()
                                          (read-requests chip serial first-request))))))

(defun attach-serials (chip)
  (attach-serial chip :uart0 33 28)
  (attach-serial chip :uart1 34 30))
