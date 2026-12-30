;;;; What a Cortex-M core holds, and the ways it reaches its memory.

(defpackage :core-state
  (:use :cl :words)
  (:export #:run-stopped #:stop-reason #:stop-run
           #:core-fault #:fault-status #:fault-address #:fault-text #:raise-fault
           #:+undefined+ #:+bad-state+ #:+bad-return+ #:+no-coprocessor+ #:+stack-over+
           #:+unaligned+ #:+precise-bus+ #:+instruction-bus+ #:+imprecise-bus+
           #:cycle-count #:+never+

           #:flags #:flags-negative #:flags-zero #:flags-carry #:flags-overflow #:flags-saturated
           #:flags-lanes #:flags-block-state #:flags-is-in-block
           #:masks-primask #:masks-faultmask #:masks-basepri #:masks-most-held #:masks-held-since
           #:hold-interrupts
           #:exceptions #:exceptions-active #:exceptions-pending #:exceptions-enabled
           #:exceptions-priorities
           #:ticker #:ticker-control #:ticker-reload #:ticker-start #:ticker-value #:ticker-flag
           #:ticker-next
           #:record-status #:record-hard-status #:record-bus-address #:record-late
           #:late-fault #:make-late-fault #:late-fault-due #:late-fault-is-flushed
           #:late-fault-fault
           #:float-unit #:float-unit-singles #:float-unit-status #:float-unit-access
           #:float-unit-context
           #:controls-vectors #:controls-system #:controls-handlers #:controls-debug
           #:progress #:progress-cycles #:progress-event #:progress-executed #:progress-is-waiting
           #:step-address #:step-block-state

           #:bus #:make-bus #:bus-fetch-half #:bus-read-bytes #:bus-write-bytes #:bus-note-text
           #:bus-finish-exception #:bus-refresh-lines #:bus-pass-time

           #:core #:make-core #:core-bus #:core-is-v8 #:core-double-unit #:core-registers
           #:core-flags #:core-masks
           #:core-exceptions #:core-ticker #:core-record #:core-float-unit #:core-controls
           #:core-progress #:core-step #:core-code #:core-traps #:core-check-code
           #:core-control #:core-stack-limit #:core-process-stack #:core-monitor
           #:core-semihost #:core-system

           #:register #:single #:read-memory #:write-memory #:note-text
           #:core-cycles #:pass-cycles #:ask-for-event #:current-exception
           #:update-signs #:update-sums #:test-condition #:read-flags #:write-flags))

(in-package :core-state)

(define-condition run-stopped (error)
  ((reason :initarg :reason :reader stop-reason))
  (:report (lambda (condition stream)
             (write-string (stop-reason condition) stream))))

(defun stop-run (control &rest arguments)
  "Ends a run. The text says why."
  (error 'run-stopped :reason (apply #'format nil control arguments)))

(define-condition core-fault (error)
  ((status :initarg :status :reader fault-status)
   (address :initarg :address :reader fault-address)
   (text :initarg :text :reader fault-text))
  (:report (lambda (condition stream)
             (write-string (fault-text condition) stream))))

(defun raise-fault (status address control &rest arguments)
  "Raises a fault that the core takes as an exception. The address may be NIL."
  (error 'core-fault
         :status status
         :address address
         :text (apply #'format nil control arguments)))

(defconstant +undefined+ (ash 1 16))
(defconstant +bad-state+ (ash 1 17))
(defconstant +bad-return+ (ash 1 18))
(defconstant +no-coprocessor+ (ash 1 19))
(defconstant +stack-over+ (ash 1 20))
(defconstant +unaligned+ (ash 1 24))
(defconstant +instruction-bus+ (ash 1 8))
(defconstant +precise-bus+ (ash 1 9))
(defconstant +imprecise-bus+ (ash 1 10))

(deftype cycle-count () '(unsigned-byte 62))
(defconstant +never+ (1- (ash 1 62)))

(defstruct flags
  (negative 0 :type bit)
  (zero 0 :type bit)
  (carry 0 :type bit)
  (overflow 0 :type bit)
  (saturated 0 :type bit)
  (lanes 0 :type (unsigned-byte 4))
  (block-state 0 :type (unsigned-byte 8))
  (is-in-block nil :type boolean))

(defstruct masks
  "Most-held is how many instructions may run in one stretch with interrupts held, or NIL for any
number. Held-since is how many had run when the present stretch began."
  (most-held nil :type (or null (integer 0)))
  (held-since 0 :type cycle-count)
  (primask 0 :type bit)
  (faultmask 0 :type bit)
  (basepri 0 :type (unsigned-byte 8)))

(defconstant +exception-count+ 528 "The 16 of the core and the 512 lines behind them.")

(defstruct exceptions
  "Active holds the numbers of the running exceptions, the innermost first."
  (active '() :type list)
  (pending '() :type list)
  (enabled (make-array +exception-count+ :element-type 'bit :initial-element 0)
   :type simple-bit-vector)
  (priorities (make-array +exception-count+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (*))))

(defstruct ticker
  "Value stood in the counter at the cycle start. Next is the cycle of its next zero, or NIL."
  (control 0 :type (unsigned-byte 3))
  (reload 0 :type (unsigned-byte 24))
  (start 0 :type cycle-count)
  (value 0 :type (unsigned-byte 24))
  (flag 0 :type bit)
  (next nil :type (or null cycle-count)))

(defstruct late-fault
  "The fault of a store that waits in the write buffer, due once so many instructions have run."
  (due 0 :type cycle-count)
  (is-flushed nil :type boolean)
  (fault nil))

(defstruct record
  (status 0 :type word)
  (hard-status 0 :type word)
  (bus-address 0 :type word)
  (late nil :type (or null late-fault)))

(defstruct float-unit
  (singles (make-array 32 :element-type 'word :initial-element 0)
   :type (simple-array word (32)))
  (status 0 :type word)
  (access 0 :type word)
  (context 0 :type word))

(defstruct controls
  (vectors 0 :type word)
  (system 0 :type word)
  (handlers 0 :type word)
  (debug 0 :type word))

(defstruct progress
  "Event is the cycle at which the bus or the ticker wants to be asked again."
  (cycles 0 :type cycle-count)
  (event 0 :type cycle-count)
  (executed 0 :type cycle-count)
  (is-waiting nil :type boolean))

(defstruct (current-step (:conc-name step-))
  "Where the running instruction stands, and the state of its IT block before it ran."
  (address 0 :type word)
  (block-state 0 :type (unsigned-byte 8)))

(defstruct bus
  "What the core asks of the machine around it. Pass-time gives the cycle of its next event."
  (fetch-half nil :type function)
  (read-bytes nil :type function)
  (write-bytes nil :type function)
  (note-text nil :type function)
  (finish-exception nil :type function)
  (refresh-lines nil :type function)
  (pass-time nil :type function))

(defstruct core
  "Check-code is NIL or gets the address and the halves of each instruction before it is decoded.
Traps is NIL or a table of the addresses at which a debugger holds the core. Semihost and system
get the calls that a breakpoint and a supervisor call make, where the machine answers them.
Double-unit is the coprocessor for f64 of the RP2350, or NIL."
  (bus nil :type bus)
  (is-v8 t :type boolean)
  (registers (make-array 16 :element-type 'word :initial-element 0) :type (simple-array word (16)))
  (flags (make-flags) :type flags)
  (masks (make-masks) :type masks)
  (exceptions (make-exceptions) :type exceptions)
  (ticker (make-ticker) :type ticker)
  (record (make-record) :type record)
  (float-unit (make-float-unit) :type float-unit)
  (double-unit nil)
  (controls (make-controls) :type controls)
  (progress (make-progress) :type progress)
  (step (make-current-step) :type current-step)
  (code nil)
  (check-code nil :type (or null function))
  (traps nil :type (or null hash-table))
  (control 0 :type (unsigned-byte 4))
  (stack-limit 0 :type word)
  (process-stack 0 :type word)
  (monitor nil :type (or null word))
  (semihost nil :type (or null function))
  (system nil :type (or null function)))

(defun hold-interrupts (core bit)
  "Holds every interrupt with 1, and lets them come with 0. A stretch that is too long ends the
run."
  (declare (type core core)
           (type bit bit))

  (let* ((masks (core-masks core))
         (executed (progress-executed (core-progress core)))
         (count (- executed (masks-held-since masks)))
         (most (masks-most-held masks)))
    (cond ((= bit (masks-primask masks)) nil)
          ((= bit 1) (setf (masks-held-since masks) executed))
          ((and most (> count most))
           (stop-run "interrupts were held for ~D instructions, and ~D are the most" count most)))

    (setf (masks-primask masks) bit)))

(defmethod print-object ((core core) stream)
  (print-unreadable-object (core stream :type t)
    (write-string (write-hex (aref (core-registers core) 15)) stream)))

(declaim (inline register (setf register) single (setf single) read-memory write-memory
                 core-cycles pass-cycles update-signs update-sums current-exception))

(defun register (core number)
  (declare (type core core)
           (type (mod 16) number))
  (aref (core-registers core) number))

(defun (setf register) (value core number)
  (declare (type core core)
           (type (mod 16) number)
           (type word value))
  (setf (aref (core-registers core) number) value))

(defun single (core number)
  (declare (type core core)
           (type (mod 32) number))
  (aref (float-unit-singles (core-float-unit core)) number))

(defun (setf single) (value core number)
  (declare (type core core)
           (type (mod 32) number)
           (type word value))
  (setf (aref (float-unit-singles (core-float-unit core)) number) value))

(defun read-memory (core address size)
  (declare (type core core)
           (type word address))
  (the word (values (funcall (bus-read-bytes (core-bus core)) address size))))

(defun write-memory (core address size value)
  (declare (type core core)
           (type word address value))
  (funcall (bus-write-bytes (core-bus core)) address size value))

(defun note-text (core control &rest arguments)
  (funcall (bus-note-text (core-bus core)) (apply #'format nil control arguments)))

(defun core-cycles (core)
  (declare (type core core))
  (progress-cycles (core-progress core)))

(defun pass-cycles (core count)
  (declare (type core core)
           (type (unsigned-byte 48) count))
  (incf (progress-cycles (core-progress core)) count))

(defun ask-for-event (core cycle)
  "Makes the core ask the machine and the ticker again at a cycle, or earlier."
  (let ((progress (core-progress core)))
    (setf (progress-event progress) (min (progress-event progress) cycle))))

(defun current-exception (core)
  (declare (type core core))
  (the fixnum (or (first (exceptions-active (core-exceptions core))) 0)))

(defun update-signs (core result)
  (declare (type core core)
           (type word result))

  (let ((flags (core-flags core)))
    (setf (flags-negative flags) (ldb (byte 1 31) result))
    (setf (flags-zero flags) (if (zerop result) 1 0))))

(defun update-sums (core result carry overflow)
  (declare (type core core))

  (let ((flags (core-flags core)))
    (update-signs core result)
    (setf (flags-carry flags) carry)
    (setf (flags-overflow flags) overflow)))

(defun test-condition (flags code)
  (declare (type flags flags)
           (type (mod 16) code))

  (let* ((is-less (/= (flags-negative flags) (flags-overflow flags)))
         (is-zero (= (flags-zero flags) 1))
         (holds (ecase (ash code -1)
                  (0 is-zero)
                  (1 (= (flags-carry flags) 1))
                  (2 (= (flags-negative flags) 1))
                  (3 (= (flags-overflow flags) 1))
                  (4 (and (= (flags-carry flags) 1) (not is-zero)))
                  (5 (not is-less))
                  (6 (not (or is-less is-zero)))
                  (7 t))))
    (if (and (oddp code) (< code 14))
        (not holds)
        holds)))

(defun read-flags (core)
  "The register xPSR."
  (let* ((flags (core-flags core))
         (state (flags-block-state flags)))
    (logior (ash (flags-negative flags) 31)
            (ash (flags-zero flags) 30)
            (ash (flags-carry flags) 29)
            (ash (flags-overflow flags) 28)
            (ash (flags-saturated flags) 27)
            (ash (ldb (byte 2 0) state) 25)
            (ash 1 24)
            (ash (flags-lanes flags) 16)
            (ash (ldb (byte 6 2) state) 10)
            (current-exception core))))

(defun write-flags (flags value)
  (setf (flags-negative flags) (ldb (byte 1 31) value))
  (setf (flags-zero flags) (ldb (byte 1 30) value))
  (setf (flags-carry flags) (ldb (byte 1 29) value))
  (setf (flags-overflow flags) (ldb (byte 1 28) value))
  (setf (flags-saturated flags) (ldb (byte 1 27) value))
  (setf (flags-lanes flags) (ldb (byte 4 16) value))
  (setf (flags-block-state flags)
        (logior (ldb (byte 2 25) value) (ash (ldb (byte 6 10) value) 2))))
