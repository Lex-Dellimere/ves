;;;; The instructions of 16 bits.

(defpackage :short-decoder
  (:use :cl :words :core-state :core-exceptions :instructions)
  (:export #:decode-short))

(in-package :short-decoder)

(declaim (inline keeps-flags))

(defun keeps-flags (core)
  "Inside an IT block the short calculations leave the flags alone."
  (declare (type core core))
  (not (flags-is-in-block (core-flags core))))

;;; Calculations

(defun make-shift (code)
  (let ((target (ldb (byte 3 0) code))
        (source (ldb (byte 3 3) code)))
    (multiple-value-bind (kind amount) (name-shift (ldb (byte 2 11) code) (ldb (byte 5 6) code))
      (action (core)
        (multiple-value-bind (result carry)
            (shift-word kind (register core source) amount (flags-carry (core-flags core)))
          (setf (register core target) result)

          (when (keeps-flags core)
            (update-signs core result)
            (setf (flags-carry (core-flags core)) carry)))))))

(defun make-three-way-sum (code)
  "Adds or subtracts a register or a number of 3 bits."
  (let ((target (ldb (byte 3 0) code))
        (source (ldb (byte 3 3) code))
        (field (ldb (byte 3 6) code))
        (takes-number (logbitp 10 code))
        (subtracts (logbitp 9 code)))
    (action (core)
      (let ((two (if takes-number field (register core field))))
        (multiple-value-bind (result carry overflow)
            (if subtracts
                (add-with-carry (register core source) (invert-word two) 1)
                (add-with-carry (register core source) two 0))
          (setf (register core target) result)

          (when (keeps-flags core)
            (update-sums core result carry overflow)))))))

(defun make-number-move (target number)
  (action (core)
    (setf (register core target) number)

    (when (keeps-flags core)
      (update-signs core number))))

(defun make-number-test (source number)
  (action (core)
    (multiple-value-bind (result carry overflow)
        (add-with-carry (register core source) (invert-word number) 1)
      (update-sums core result carry overflow))))

(defun make-number-sum (target two carry-in)
  (declare (type word two)
           (type bit carry-in))

  (action (core)
    (multiple-value-bind (result carry overflow)
        (add-with-carry (register core target) two carry-in)
      (setf (register core target) result)

      (when (keeps-flags core)
        (update-sums core result carry overflow)))))

(defun decode-number (code)
  (let ((target (ldb (byte 3 8) code))
        (number (ldb (byte 8 0) code)))
    (ecase (ldb (byte 2 11) code)
      (0 (make-number-move target number))
      (1 (make-number-test target number))
      (2 (make-number-sum target number 0))
      (3 (make-number-sum target (invert-word number) 1)))))

(defun make-bit-calculation (target source calculate-result writes)
  "Calculate-result gets both registers. A calculation that does not write only sets the flags."
  (declare (type function calculate-result))

  (action (core)
    (let ((result (funcall calculate-result (register core target) (register core source))))
      (declare (type word result))

      (when writes
        (setf (register core target) result))

      (when (or (not writes) (keeps-flags core))
        (update-signs core result)))))

(defun make-shift-by-register (target source kind)
  (action (core)
    (multiple-value-bind (result carry)
        (shift-word kind
                    (register core target)
                    (ldb (byte 8 0) (register core source))
                    (flags-carry (core-flags core)))
      (setf (register core target) result)

      (when (keeps-flags core)
        (update-signs core result)
        (setf (flags-carry (core-flags core)) carry)))))

(defun make-sum-of-registers (target source add writes)
  "Add gets the core and both registers, and gives a sum with its carry and overflow."
  (declare (type function add))

  (action (core)
    (multiple-value-bind (result carry overflow)
        (funcall add core (register core target) (register core source))
      (declare (type word result))

      (when writes
        (setf (register core target) result))

      (when (or (not writes) (keeps-flags core))
        (update-sums core result carry overflow)))))

(defun multiply-words (one two)
  (declare (type word one two))
  (ldb (byte 32 0) (* one two)))

(defun second-inverted (one two)
  (declare (ignore one))
  (invert-word two))

(defun add-with-flag (core one two)
  (add-with-carry one two (flags-carry (core-flags core))))

(defun subtract-with-flag (core one two)
  (add-with-carry one (invert-word two) (flags-carry (core-flags core))))

(defun subtract-from-zero (core one two)
  (declare (ignore core one))
  (add-with-carry (invert-word two) 0 1))

(defun subtract-words (core one two)
  (declare (ignore core))
  (add-with-carry one (invert-word two) 1))

(defun add-words (core one two)
  (declare (ignore core))
  (add-with-carry one two 0))

(defun decode-two-registers (code)
  (let ((target (ldb (byte 3 0) code))
        (source (ldb (byte 3 3) code)))
    (ecase (ldb (byte 4 6) code)
      (0 (make-bit-calculation target source #'logand t))
      (1 (make-bit-calculation target source #'logxor t))
      (2 (make-shift-by-register target source 0))
      (3 (make-shift-by-register target source 1))
      (4 (make-shift-by-register target source 2))
      (5 (make-sum-of-registers target source #'add-with-flag t))
      (6 (make-sum-of-registers target source #'subtract-with-flag t))
      (7 (make-shift-by-register target source 3))
      (8 (make-bit-calculation target source #'logand nil))
      (9 (make-sum-of-registers target source #'subtract-from-zero t))
      (10 (make-sum-of-registers target source #'subtract-words nil))
      (11 (make-sum-of-registers target source #'add-words nil))
      (12 (make-bit-calculation target source #'logior t))
      (13 (make-bit-calculation target source #'multiply-words t))
      (14 (make-bit-calculation target source #'logandc2 t))
      (15 (make-bit-calculation target source #'second-inverted t)))))

;;; Calculations and jumps with all 16 registers

(declaim (inline read-with-place))

(defun read-with-place (core number here)
  "The value of a register, where register 15 gives the place behind the next instruction."
  (if (= number 15)
      here
      (register core number)))

(defun make-high-sum (target source here)
  (let ((thumb-bit (if (= target 15) 1 0)))
    (action (core)
      (let ((sum (+ (read-with-place core target here) (read-with-place core source here))))
        (write-register core target (logior (to-word sum) thumb-bit))))))

(defun make-high-test (target source here)
  (action (core)
    (multiple-value-bind (result carry overflow)
        (add-with-carry (read-with-place core target here)
                        (invert-word (read-with-place core source here))
                        1)
      (update-sums core result carry overflow))))

(defun make-high-move (target source here)
  (let ((thumb-bit (if (= target 15) 1 0)))
    (action (core)
      (write-register core target (logior (read-with-place core source here) thumb-bit)))))

(defun make-register-jump (source here links)
  (let ((link (logior (- here 2) 1)))
    (action (core)
      (let ((target (read-with-place core source here)))
        (when links
          (setf (register core 14) link))

        (pass-cycles core 1)
        (branch-to core target)))))

(defun decode-high-registers (address code)
  (let ((target (logior (ldb (byte 3 0) code) (ash (ldb (byte 1 7) code) 3)))
        (source (ldb (byte 4 3) code))
        (here (+ address 4)))
    (ecase (ldb (byte 2 8) code)
      (0 (make-high-sum target source here))
      (1 (make-high-test target source here))
      (2 (make-high-move target source here))
      (3 (unless (zerop (ldb (byte 3 0) code))
           (reject-code address code))

         (make-register-jump source here (logbitp 7 code))))))

;;; Loads and stores

(defun make-literal-load (address code)
  (let ((place (+ (find-literal-base address) (* 4 (ldb (byte 8 0) code)))))
    (make-load 4 (ldb (byte 3 8) code) (lambda (core)
                                         (declare (ignore core))
                                         place))))

(defun decode-indexed-access (code)
  "An access at the sum of two registers."
  (let ((number (ldb (byte 3 0) code))
        (base (ldb (byte 3 3) code))
        (index (ldb (byte 3 6) code)))
    (destructuring-bind (stores size is-signed)
        (nth (ldb (byte 3 9) code)
             '((t 4 nil) (t 2 nil) (t 1 nil) (nil 1 t) (nil 4 nil) (nil 2 nil) (nil 1 nil)
               (nil 2 t)))
      (make-access stores size is-signed number (lambda (core)
                                                  (+ (register core base)
                                                     (register core index)))))))

(defun make-access-behind (code size number base step)
  "An access so many bytes behind a register. Bit 11 of the code says that it loads."
  (declare (type (mod 16) base)
           (type (unsigned-byte 12) step))

  (make-access (not (logbitp 11 code)) size nil number (lambda (core)
                                                         (+ (register core base) step))))

(defun decode-access-behind (code size)
  (make-access-behind code
                      size
                      (ldb (byte 3 0) code)
                      (ldb (byte 3 3) code)
                      (* size (ldb (byte 5 6) code))))

(defun decode-stack-access (code)
  (make-access-behind code 4 (ldb (byte 3 8) code) 13 (* 4 (ldb (byte 8 0) code))))

(defun decode-transfer-of-many (code)
  "STM and LDM. A load leaves the base alone when the base is in the list."
  (let ((base (ldb (byte 3 8) code))
        (loads (logbitp 11 code)))
    (make-transfer-of-many base
                           (ldb (byte 8 0) code)
                           :loads loads
                           :writes-back (not (and loads (logbitp base code))))))

;;; Addresses and the stack

(defun decode-address (address code)
  (let ((target (ldb (byte 3 8) code))
        (step (* 4 (ldb (byte 8 0) code)))
        (literal-base (find-literal-base address)))
    (if (logbitp 11 code)
        (action (core)
          (setf (register core target) (to-word (+ (register core 13) step))))
        (action (core)
          (setf (register core target) (to-word (+ literal-base step)))))))

(defun make-stack-move (code)
  (let* ((size (* 4 (ldb (byte 7 0) code)))
         (step (if (logbitp 7 code) (- size) size)))
    (action (core)
      (setf (register core 13) (to-word (+ (register core 13) step))))))

(defun decode-push (code)
  (make-transfer-of-many 13
                         (logior (ldb (byte 8 0) code) (ash (ldb (byte 1 8) code) 14))
                         :goes-down t
                         :writes-back t))

(defun decode-pop (code)
  (make-transfer-of-many 13
                         (logior (ldb (byte 8 0) code) (ash (ldb (byte 1 8) code) 15))
                         :loads t
                         :writes-back t))

;;; The other short instructions

(defun make-zero-jump (address code)
  "CBZ and CBNZ."
  (let ((source (ldb (byte 3 0) code))
        (target (+ address 4 (* 64 (ldb (byte 1 9) code)) (* 2 (ldb (byte 5 3) code))))
        (wants-zero (not (logbitp 11 code))))
    (action (core)
      (when (eq (zerop (register core source)) wants-zero)
        (setf (register core 15) target)
        (pass-cycles core 1)))))

(defun make-extension (code)
  (let ((target (ldb (byte 3 0) code))
        (source (ldb (byte 3 3) code))
        (size (if (logbitp 6 code) 8 16))
        (is-signed (not (logbitp 7 code))))
    (action (core)
      (let ((value (register core source)))
        (setf (register core target)
              (if is-signed (extend-sign value size) (ldb (byte size 0) value)))))))

(defun make-reversal (code reverse)
  (declare (type function reverse))

  (let ((target (ldb (byte 3 0) code))
        (source (ldb (byte 3 3) code)))
    (action (core)
      (setf (register core target) (funcall reverse (register core source))))))

(defun reverse-low-half (value)
  (extend-sign (reverse-bytes-of-halves value) 16))

(defun decode-reversal (address code)
  (ecase (ldb (byte 2 6) code)
    (0 (make-reversal code #'reverse-bytes))
    (1 (make-reversal code #'reverse-bytes-of-halves))
    (2 (reject-code address code))
    (3 (make-reversal code #'reverse-low-half))))

(defun make-mask-change (address code)
  "CPSIE and CPSID."
  (let ((mask (ldb (byte 1 4) code)))
    (unless (= (ldb (byte 3 5) code) 3)
      (reject-code address code))

    (action (core)
      (when (logbitp 1 code)
        (hold-interrupts core mask))

      (when (logbitp 0 code)
        (setf (masks-faultmask (core-masks core)) mask)))))

(defun break-alone (core address)
  "A breakpoint with no debugger is a fault."
  (let ((record (core-record core)))
    (setf (record-hard-status record) (logior (record-hard-status record) (ash 1 31))))

  (when (<= (read-running-level core) -1)
    (stop-run "lockup: a breakpoint at ~A inside a fault" (write-hex address)))

  (note-text core "a breakpoint at ~A with no debugger" (write-hex address))
  (take-exception core 3 address))

(defun make-breakpoint (address code)
  (let ((number (ldb (byte 8 0) code)))
    (action (core)
      (let ((semihost (core-semihost core)))
        (if semihost
            (funcall semihost core number)
            (break-alone core address))))))

(defun make-block-start (state)
  "IT."
  (action (core)
    (setf (flags-block-state (core-flags core)) state)))

(defun decode-block-or-hint (code)
  (if (zerop (ldb (byte 4 0) code))
      (make-hint (ldb (byte 4 4) code))
      (make-block-start (ldb (byte 8 0) code))))

(defun decode-rest (address code)
  (case (ldb (byte 4 8) code)
    (0 (make-stack-move code))
    ((1 3 9 11) (make-zero-jump address code))
    (2 (make-extension code))
    ((4 5) (decode-push code))
    (6 (make-mask-change address code))
    (10 (decode-reversal address code))
    ((12 13) (decode-pop code))
    (14 (make-breakpoint address code))
    (15 (decode-block-or-hint code))
    (t (reject-code address code))))

(defun make-supervisor-call (address number)
  (action (core)
    (let ((system (core-system core)))
      (unless system
        (stop-run "a supervisor call at ~A" (write-hex address)))

      (funcall system core number))))

(defun make-conditional-jump (address condition step)
  (let ((target (to-word (+ address 4 step))))
    (action (core)
      (when (test-condition (core-flags core) condition)
        (setf (register core 15) target)
        (pass-cycles core 1)))))

(defun decode-conditional-jump (address code)
  (let ((condition (ldb (byte 4 8) code)))
    (case condition
      (14 (reject-code address code))
      (15 (make-supervisor-call address (ldb (byte 8 0) code)))
      (t (make-conditional-jump address condition (* 2 (read-signed code 8)))))))

(defun decode-registers (address code)
  "The codes that begin with 0100."
  (case (ldb (byte 2 10) code)
    (0 (decode-two-registers code))
    (1 (decode-high-registers address code))
    (t (make-literal-load address code))))

(defun decode-short (address code)
  (declare (type word address)
           (type half code))

  (case (ldb (byte 4 12) code)
    ((0 1) (if (= (ldb (byte 2 11) code) 3)
               (make-three-way-sum code)
               (make-shift code)))
    ((2 3) (decode-number code))
    (4 (decode-registers address code))
    (5 (decode-indexed-access code))
    (6 (decode-access-behind code 4))
    (7 (decode-access-behind code 1))
    (8 (decode-access-behind code 2))
    (9 (decode-stack-access code))
    (10 (decode-address address code))
    (11 (decode-rest address code))
    (12 (decode-transfer-of-many code))
    (13 (decode-conditional-jump address code))
    (14 (make-jump address (* 2 (read-signed code 11))))
    (t (reject-code address code))))
