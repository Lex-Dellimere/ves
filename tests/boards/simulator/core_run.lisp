;;;; Fetches, decodes and runs the instructions of a core.

(defpackage :core-run
  (:use :cl :words :core-state :core-ticker :core-exceptions :single-floats
        :short-decoder :long-memory :long-data :long-multiply :long-control :float-decoder
        :double-decoder)
  (:export #:run-core #:step-core #:fail-later #:attach-code
           #:keep-instruction #:make-code #:copy-instructions-below #:forget-code))

(in-package :core-run)

;;; Decoded instructions are kept in pages of 4 KiB. A program may write new code into RAM, so only
;;; what lies below RAM is kept.

(defconstant +first-ram+ #x20000000)
(defconstant +page-bits+ 12)
(defconstant +page-count+ (ash +first-ram+ (- +page-bits+)))
(defconstant +page-size+ (ash 1 (1- +page-bits+)))

(defstruct instruction
  (act nil :type function)
  (size 0 :type (mod 5)))

(deftype page () `(simple-vector ,+page-size+))
(deftype code () `(simple-vector ,+page-count+))

(defun make-code ()
  (make-array +page-count+ :initial-element nil))

(defun attach-code (core)
  (setf (core-code core) (make-code)))

(declaim (inline find-instruction))

(defun find-instruction (code address)
  (declare (type code code)
           (type (unsigned-byte 29) address))

  (let ((page (svref code (ash address (- +page-bits+)))))
    (and page
         (svref (the page page) (ldb (byte (1- +page-bits+) 1) address)))))

(defun keep-instruction (code address act size)
  (declare (type code code)
           (type (unsigned-byte 29) address))

  (let* ((index (ash address (- +page-bits+)))
         (page (or (svref code index)
                   (setf (svref code index) (make-array +page-size+ :initial-element nil)))))
    (setf (svref page (ldb (byte (1- +page-bits+) 1) address))
          (make-instruction :act act :size size))))

(defun copy-instructions-below (code end)
  "New code that knows the instructions of the pages below an address, and no others."
  (let ((kept (make-code)))
    (replace kept code :end2 (ash end (- +page-bits+)))
    kept))

(defun forget-code (code start end)
  "Drops the instructions of every page that a range of addresses touches."
  (fill code nil
        :start (ash (max 0 (- start 4)) (- +page-bits+))
        :end (min +page-count+ (1+ (ash (1- end) (- +page-bits+))))))

;;; Decoding

(defun fetch-half (core address)
  (handler-case (funcall (bus-fetch-half (core-bus core)) address)
    (core-fault ()
      (raise-fault +instruction-bus+ nil "no code at ~A" (write-hex address)))))

(defun decode-long (address one two)
  (cond ((= (ldb (byte 7 9) one) #b1110100)
         (if (logbitp 6 one)
             (decode-long-pair address one two)
             (decode-long-many address one two)))
        ((= (ldb (byte 7 9) one) #b1110101) (decode-shifted one two))
        ((is-double-code one two) (decode-double-code address one two))
        ((member (ldb (byte 6 10) one) '(#b111011 #b111111)) (decode-float-code address one two))
        ((and (= (ldb (byte 5 11) one) #b11110) (logbitp 15 two)) (decode-control address one two))
        ((= (ldb (byte 5 11) one) #b11110)
         (if (logbitp 9 one)
             (decode-plain address one two)
             (decode-modified one two)))
        ((= (ldb (byte 7 9) one) #b1111100) (decode-long-access address one two))
        ((= (ldb (byte 8 8) one) #b11111010) (decode-register-forms address one two))
        ((= (ldb (byte 9 7) one) #b111110110) (decode-multiply one two))
        (t (decode-long-multiply address one two))))

(defun is-long (half)
  (> (ldb (byte 5 11) half) #b11100))

(defun decode-instruction (core address)
  "The action of the instruction at an address, and its size."
  (let* ((one (fetch-half core address))
         (two (and (is-long one) (fetch-half core (to-word (+ address 2))))))
    (when (core-check-code core)
      (funcall (core-check-code core) address one two))

    (if two
        (values (decode-long address one two) 4)
        (values (decode-short address one) 2))))

;;; One instruction

(declaim (inline advance-block find-action))

(defun advance-block (state)
  "The state of an IT block after one of its instructions."
  (declare (type (unsigned-byte 8) state))

  (if (zerop (ldb (byte 3 0) state))
      0
      (logior (logand state #xE0) (logand (ash state 1) #x1F))))

(defun decode-and-keep (core address)
  (multiple-value-bind (act size) (decode-instruction core address)
    (when (< address +first-ram+)
      (keep-instruction (core-code core) address act size))

    (values act size)))

(defun find-action (core address)
  (declare (type core core)
           (type word address))

  (let ((known (and (< address +first-ram+)
                    (find-instruction (core-code core) address))))
    (if known
        (values (instruction-act (the instruction known)) (instruction-size known))
        (decode-and-keep core address))))

(defun act-in-block (core act state)
  "Runs an instruction of an IT block when its condition holds."
  (declare (type function act)
           (type (unsigned-byte 8) state))

  (let ((flags (core-flags core)))
    (setf (flags-block-state flags) (advance-block state))

    (when (test-condition flags (ash state -4))
      (setf (flags-is-in-block flags) t)
      (funcall act core)
      (setf (flags-is-in-block flags) nil))))

(defun check-stack (core)
  (declare (type core core))
  (when (< (register core 13) (core-stack-limit core))
    (stop-run "the stack is at ~A, below its limit ~A"
              (write-hex (register core 13))
              (write-hex (core-stack-limit core)))))

(declaim (inline run-instruction))

(defun run-instruction (core)
  "Runs one instruction. Its place and the state of its IT block are kept for a fault."
  (declare (type core core))

  (let* ((address (register core 15))
         (step (core-step core))
         (progress (core-progress core))
         (state (flags-block-state (core-flags core))))
    (setf (step-address step) address)
    (setf (step-block-state step) state)

    (multiple-value-bind (act size) (find-action core address)
      (declare (type function act)
               (type (mod 5) size))
      (incf (progress-executed progress))
      (incf (progress-cycles progress))
      (setf (register core 15) (to-word (+ address size)))

      (if (zerop state)
          (funcall act core)
          (act-in-block core act state)))

    (check-stack core)))

(defun take-fault-of-step (core fault)
  "Takes a fault that the last instruction ended in."
  (let ((step (core-step core))
        (flags (core-flags core)))
    (setf (flags-is-in-block flags) nil)
    (setf (flags-block-state flags) (step-block-state step))
    (take-fault core fault (step-address step))))

;;; Late faults of stores

(defun fail-later (core steps text)
  "A store waits in the write buffer, and its fault comes this many instructions later."
  (let ((executed (progress-executed (core-progress core)))
        (fault (make-condition 'core-fault :status +imprecise-bus+ :address nil :text text)))
    (setf (record-late (core-record core))
          (make-late-fault :due (+ executed steps) :fault fault))))

(defun is-late-fault-due (core)
  (declare (type core core))

  (let ((late (record-late (core-record core))))
    (and late
         (>= (progress-executed (core-progress core)) (late-fault-due late)))))

(defun take-late-fault (core)
  (let ((late (shiftf (record-late (core-record core)) nil)))
    (take-fault core (late-fault-fault late) (register core 15))))

;;; Runs

(defun step-core (core)
  "Runs one instruction, or takes the fault that it or an earlier store ends in."
  (if (is-late-fault-due core)
      (take-late-fault core)
      (handler-case (run-instruction core)
        (core-fault (fault)
          (take-fault-of-step core fault)))))

(defun pass-time (core)
  (let* ((progress (core-progress core))
         (ticker (core-ticker core)))
    (setf (progress-event progress) +never+)
    (pass-ticks core)

    (when (ticker-next ticker)
      (ask-for-event core (ticker-next ticker)))

    (ask-for-event core (funcall (bus-pass-time (core-bus core))))))

(defun take-pending (core)
  (let ((number (and (exceptions-pending (core-exceptions core))
                     (find-next-exception core))))
    (when number
      (setf (progress-is-waiting (core-progress core)) nil)
      (take-exception core number (register core 15)))))

(defun wakes-up (core)
  (let ((exceptions (core-exceptions core)))
    (some (lambda (number) (is-ready exceptions number))
          (exceptions-pending exceptions))))

(defun wait-for-event (core)
  (let ((progress (core-progress core)))
    (when (= (progress-event progress) +never+)
      (stop-run "the core sleeps and nothing can wake it"))

    (setf (progress-cycles progress)
          (max (progress-event progress) (1+ (progress-cycles progress))))

    ;; A core that sleeps with interrupts held wakes for them, so a stretch ends here.
    (setf (masks-held-since (core-masks core)) (progress-executed progress))))

(defun prepare-step (core)
  "Lets time pass and takes an exception. Gives whether the core may run its next instruction."
  (let ((progress (core-progress core)))
    (when (>= (progress-cycles progress) (progress-event progress))
      (pass-time core))

    (take-pending core)

    (cond ((not (progress-is-waiting progress)) t)
          ((wakes-up core) (setf (progress-is-waiting progress) nil) t)
          (t (wait-for-event core) nil))))

(declaim (inline needs-attention))

(defun needs-attention (core progress)
  (declare (type core core)
           (type progress progress))
  (or (>= (progress-cycles progress) (progress-event progress))
      (exceptions-pending (core-exceptions core))
      (progress-is-waiting progress)
      (record-late (core-record core))))

(defun is-trapped (core)
  (and (core-traps core)
       (gethash (register core 15) (core-traps core))))

(defun run-stretch (core end)
  "Runs instructions as long as neither time, an exception nor a debugger asks for more. The first
one needs no check."
  (declare (type core core)
           (type cycle-count end)
           (optimize (speed 2)))

  (let ((progress (core-progress core)))
    (handler-case
        (loop do (run-instruction core)
              until (or (needs-attention core progress)
                        (>= (progress-executed progress) end)
                        (core-traps core)))
      (core-fault (fault)
        (take-fault-of-step core fault)))))

(defun run-next (core end)
  (if (is-late-fault-due core)
      (take-late-fault core)
      (run-stretch core end)))

(defun run-core (core most)
  "Runs so many instructions, or until a debugger wants the core held. Gives :HELD or :DONE."
  (let* ((progress (core-progress core))
         (end (min +never+ (+ (progress-executed progress) most))))
    (with-plain-floats
      (loop while (< (progress-executed progress) end)
            do (when (prepare-step core)
                 (when (is-trapped core)
                   (return :held))

                 (run-next core end))
            finally (return :done)))))
