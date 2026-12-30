;;;; The instructions of 32 bits that calculate with registers and numbers.

(defpackage :long-data
  (:use :cl :words :core-state :core-exceptions :instructions)
  (:export #:decode-shifted #:decode-modified #:decode-plain #:decode-register-forms))

(in-package :long-data)

(defun reject-halves (address one two)
  (reject-code address (logior (ash one 16) two)))

(defun read-number-field (one two)
  "The 12 bits of a number that lie in both halves."
  (logior (ash (ldb (byte 1 10) one) 11)
          (ash (ldb (byte 3 12) two) 8)
          (ldb (byte 8 0) two)))

(defun read-shift-field (two)
  (logior (ash (ldb (byte 3 12) two) 2) (ldb (byte 2 6) two)))

;;; Two numbers and a result

(defun move-value (core kind value carry keeps-flags)
  "ORR and ORN without a first register, which are MOV and MVN."
  (let ((result (if (= kind 2) value (invert-word value))))
    (when keeps-flags
      (update-signs core result)
      (setf (flags-carry (core-flags core)) carry))

    result))

(defun store-result (core kind source target value carry keeps-flags)
  "Calculates with a register and a value. A calculation that only sets flags names register 15."
  (declare (type core core)
           (type (mod 16) kind source target)
           (type word value)
           (type bit carry))

  (cond ((and (= target 15) keeps-flags (member kind '(0 4 8 13)))
         (calculate core kind (register core source) value carry t))
        ((and (= source 15) (or (= kind 2) (= kind 3)))
         (write-register core target (move-value core kind value carry keeps-flags)))
        (t
         (write-register core
                         target
                         (calculate core kind (register core source) value carry keeps-flags)))))

(defun make-half-join (target one two kind amount takes-top)
  "PKHBT and PKHTB."
  (action (core)
    (let* ((shifted (shift-word kind
                                (register core two)
                                amount
                                (flags-carry (core-flags core))))
           (plain (register core one))
           (low (if takes-top shifted plain))
           (high (if takes-top plain shifted)))
      (setf (register core target)
            (logior (ldb (byte 16 0) low) (logand high #xFFFF0000))))))

(defun decode-shifted (one two)
  (let ((kind (ldb (byte 4 5) one))
        (keeps-flags (logbitp 4 one))
        (source (ldb (byte 4 0) one))
        (target (ldb (byte 4 8) two))
        (other (ldb (byte 4 0) two)))
    (multiple-value-bind (shift amount) (name-shift (ldb (byte 2 4) two) (read-shift-field two))
      (if (= kind 6)
          (make-half-join target source other shift amount (logbitp 5 two))
          (action (core)
            (multiple-value-bind (value carry)
                (shift-word shift
                            (register core other)
                            amount
                            (flags-carry (core-flags core)))
              (store-result core kind source target value carry keeps-flags)))))))

(defun decode-modified (one two)
  (let ((kind (ldb (byte 4 5) one))
        (keeps-flags (logbitp 4 one))
        (source (ldb (byte 4 0) one))
        (target (ldb (byte 4 8) two)))
    (multiple-value-bind (value carry) (expand-immediate (read-number-field one two))
      (action (core)
        (store-result core
                      kind
                      source
                      target
                      value
                      (or carry (flags-carry (core-flags core)))
                      keeps-flags)))))

;;; Plain numbers and fields of bits

(defun make-plain-sum (address source target step)
  (declare (type (signed-byte 13) step))

  (let ((literal-base (find-literal-base address)))
    (action (core)
      (let ((base (if (= source 15) literal-base (register core source))))
        (write-register core target (to-word (+ base step)))))))

(defun make-low-half (target number)
  "MOVW."
  (action (core)
    (setf (register core target) number)))

(defun make-high-half (target number)
  "MOVT."
  (action (core)
    (setf (ldb (byte 16 16) (register core target)) number)))

(defun make-saturation (source target size amount kind is-unsigned)
  "SSAT and USAT."
  (action (core)
    (let ((value (shift-word kind (register core source) amount 0)))
      (setf (register core target) (keep-in-range core (to-signed value) size is-unsigned)))))

(defun make-saturation-of-halves (source target size is-unsigned)
  "SSAT16 and USAT16."
  (action (core)
    (let* ((value (register core source))
           (low (keep-in-range core (read-signed value 16) size is-unsigned))
           (high (keep-in-range core (read-signed (ash value -16) 16) size is-unsigned)))
      (setf (register core target)
            (logior (ldb (byte 16 0) low) (ash (ldb (byte 16 0) high) 16))))))

(defun decode-saturation (source target one two)
  (let* ((is-unsigned (logbitp 7 one))
         (size (+ (ldb (byte 5 0) two) (if is-unsigned 0 1)))
         (amount (read-shift-field two))
         (shifts-right (logbitp 5 one)))
    (if (and shifts-right (zerop amount))
        (make-saturation-of-halves source target size is-unsigned)
        (make-saturation source target size amount (if shifts-right 2 0) is-unsigned))))

(defun make-field-read (source target place size is-signed)
  "SBFX and UBFX."
  (declare (type (integer 1 32) size)
           (type (mod 32) place))

  (action (core)
    (let ((field (ldb (byte size 0) (ash (register core source) (- place)))))
      (setf (register core target) (if is-signed (extend-sign field size) field)))))

(defun make-field-write (source target place last)
  "BFI, and BFC when the source is register 15."
  (let ((mask (logandc2 (1- (ash 1 (1+ last))) (1- (ash 1 place)))))
    (action (core)
      (let ((given (if (= source 15) 0 (to-word (ash (register core source) place)))))
        (setf (register core target)
              (logior (logandc2 (register core target) mask) (logand given mask)))))))

(defun decode-plain (address one two)
  (let ((source (ldb (byte 4 0) one))
        (target (ldb (byte 4 8) two))
        (number (read-number-field one two))
        (place (read-shift-field two))
        (last (ldb (byte 5 0) two)))
    (case (ldb (byte 5 4) one)
      (0 (make-plain-sum address source target number))
      (10 (make-plain-sum address source target (- number)))
      (4 (make-low-half target (logior (ash source 12) number)))
      (12 (make-high-half target (logior (ash source 12) number)))
      ((16 18 24 26) (decode-saturation source target one two))
      (20 (make-field-read source target place (1+ last) t))
      (28 (make-field-read source target place (1+ last) nil))
      (22 (make-field-write source target place last))
      (t (reject-halves address one two)))))

;;; Shifts by a register, extensions and reversals

(defun make-long-shift (target source amounts kind keeps-flags)
  (action (core)
    (multiple-value-bind (result carry)
        (shift-word kind
                    (register core source)
                    (ldb (byte 8 0) (register core amounts))
                    (flags-carry (core-flags core)))
      (setf (register core target) result)

      (when keeps-flags
        (update-signs core result)
        (setf (flags-carry (core-flags core)) carry)))))

(defun extend-two-bytes (value base is-signed)
  "Extends the bytes 0 and 2 to halves, and adds the halves of a base."
  (declare (type word value base))

  (flet ((extend (place)
           (let ((field (ldb (byte 8 place) value)))
             (+ (if is-signed (read-signed field 8) field)
                (ldb (byte 16 place) base)))))
    (declare (inline extend))
    (logior (ldb (byte 16 0) (extend 0))
            (ash (ldb (byte 16 0) (extend 16)) 16))))

(defun make-extension (target source base amount extend)
  "Turns a register, extends a part of it, and adds a base unless that is register 15."
  (declare (type function extend))

  (action (core)
    (let ((value (rotate-right (register core source) amount))
          (first (if (= base 15) 0 (register core base))))
      (setf (register core target) (funcall extend value first)))))

(defun add-extended (value base size is-signed)
  (declare (type word value base)
           (type (integer 1 32) size))
  (to-word (+ base (if is-signed (read-signed value size) (ldb (byte size 0) value)))))

(defun find-extension (kind)
  (ecase kind
    (0 (lambda (value base) (add-extended value base 16 t)))
    (1 (lambda (value base) (add-extended value base 16 nil)))
    (2 (lambda (value base) (extend-two-bytes value base t)))
    (3 (lambda (value base) (extend-two-bytes value base nil)))
    (4 (lambda (value base) (add-extended value base 8 t)))
    (5 (lambda (value base) (add-extended value base 8 nil)))))

(defun make-held-sum (target one two doubles subtracts)
  "QADD, QDADD, QSUB and QDSUB."
  (action (core)
    (let* ((first (to-signed (register core two)))
           (plain (to-signed (register core one)))
           (second (if doubles
                       (to-signed (keep-in-range core (* 2 plain) 32 nil))
                       plain))
           (result (if subtracts (- first second) (+ first second))))
      (setf (register core target) (keep-in-range core result 32 nil)))))

(defun make-long-reversal (target source reverse)
  (declare (type function reverse))

  (action (core)
    (setf (register core target) (funcall reverse (register core source)))))

(defun reverse-low-half (value)
  (extend-sign (reverse-bytes-of-halves value) 16))

(defun count-leading-zeros (value)
  (declare (type word value))
  (- 32 (integer-length value)))

(defun make-lane-choice (target one two)
  "SEL."
  (action (core)
    (let ((lanes (flags-lanes (core-flags core)))
          (chosen 0))
      (declare (type word chosen))

      (dotimes (index 4)
        (let ((source (register core (if (logbitp index lanes) one two))))
          (setf chosen (logior chosen (logand source (ash #xFF (* 8 index)))))))

      (setf (register core target) chosen))))

(defun decode-other-forms (address one two)
  (let* ((source (ldb (byte 4 0) one))
         (target (ldb (byte 4 8) two))
         (other (ldb (byte 4 0) two))
         (sort (ldb (byte 2 4) two)))
    (case (logior (ash (ldb (byte 2 4) one) 4) sort)
      ((0 1 2 3) (make-held-sum target source other (logbitp 0 sort) (logbitp 1 sort)))
      (16 (make-long-reversal target other #'reverse-bytes))
      (17 (make-long-reversal target other #'reverse-bytes-of-halves))
      (18 (make-long-reversal target other #'reverse-bits))
      (19 (make-long-reversal target other #'reverse-low-half))
      (32 (make-lane-choice target source other))
      (48 (make-long-reversal target other #'count-leading-zeros))
      (t (reject-halves address one two)))))

;;; Sums and differences of bytes and halves side by side

(defstruct lane-form
  "How the lanes add: crossed ones take the other half of the second register. Ending says what
becomes of a sum that leaves its lane: it wraps, it is held in range, or it is halved."
  (size 8 :type (member 8 16))
  (adds-low t :type boolean)
  (adds-high t :type boolean)
  (is-crossed nil :type boolean)
  (is-unsigned nil :type boolean)
  (ending :wraps :type (member :wraps :holds :halves)))

(defun name-lane-form (kind sort)
  "The form that an instruction names, or NIL."
  (let ((ending (nth (ldb (byte 2 0) sort) '(:wraps :holds :halves nil)))
        (shape (case kind
                 (0 '(8 t t nil))
                 (1 '(16 t t nil))
                 (2 '(16 nil t t))
                 (4 '(8 nil nil nil))
                 (5 '(16 nil nil nil))
                 (6 '(16 t nil t)))))
    (when (and ending shape)
      (destructuring-bind (size adds-low adds-high is-crossed) shape
        (make-lane-form :size size
                        :adds-low adds-low
                        :adds-high adds-high
                        :is-crossed is-crossed
                        :is-unsigned (logbitp 2 sort)
                        :ending ending)))))

(defun read-lane (form value index)
  (let ((field (ldb (byte (lane-form-size form) (* index (lane-form-size form))) value)))
    (if (lane-form-is-unsigned form)
        field
        (read-signed field (lane-form-size form)))))

(defun add-lanes (form one two index)
  "The exact sum or difference in a lane, and whether it adds."
  (let* ((other (if (lane-form-is-crossed form) (- 1 index) index))
         (adds (if (and (lane-form-is-crossed form) (zerop index))
                   (lane-form-adds-low form)
                   (lane-form-adds-high form)))
         (first (read-lane form one index))
         (second (read-lane form two other)))
    (values (if adds (+ first second) (- first second)) adds)))

(defun is-lane-good (form total adds)
  "What the flags GE say of a lane: no borrow, a carry, or a sum that is not negative."
  (if (and (lane-form-is-unsigned form) adds)
      (>= total (ash 1 (lane-form-size form)))
      (>= total 0)))

(defun end-lane (form total)
  (let* ((size (lane-form-size form))
         (low (if (lane-form-is-unsigned form) 0 (- (ash 1 (1- size)))))
         (high (+ low (1- (ash 1 size)))))
    (ldb (byte size 0)
         (ecase (lane-form-ending form)
           (:wraps total)
           (:holds (max low (min high total)))
           (:halves (ash total -1))))))

(defun calculate-lanes (form one two)
  "The result, and the bits of GE."
  (let* ((size (lane-form-size form))
         (count (/ 32 size))
         (flags-of-lane (if (= count 4) #b1 #b11))
         (result 0)
         (good-lanes 0))
    (dotimes (index count (values result good-lanes))
      (multiple-value-bind (total adds) (add-lanes form one two index)
        (setf result (logior result (ash (end-lane form total) (* index size))))

        (when (is-lane-good form total adds)
          (setf good-lanes (logior good-lanes (ash flags-of-lane (* index (/ 4 count))))))))))

(defun decode-lanes (address one two)
  (let ((form (name-lane-form (ldb (byte 3 4) one) (ldb (byte 3 4) two)))
        (source (ldb (byte 4 0) one))
        (target (ldb (byte 4 8) two))
        (other (ldb (byte 4 0) two)))
    (unless form
      (reject-halves address one two))

    (action (core)
      (multiple-value-bind (result good-lanes)
          (calculate-lanes form (register core source) (register core other))
        (setf (register core target) result)

        (when (eq (lane-form-ending form) :wraps)
          (setf (flags-lanes (core-flags core)) good-lanes))))))

(defun decode-register-forms (address one two)
  (let ((kind (ldb (byte 4 4) one))
        (sort (ldb (byte 4 4) two))
        (source (ldb (byte 4 0) one))
        (target (ldb (byte 4 8) two))
        (other (ldb (byte 4 0) two)))
    (cond ((/= (ldb (byte 4 12) two) 15) (reject-halves address one two))
          ((and (< kind 8) (zerop sort))
           (make-long-shift target source other (ash kind -1) (oddp kind)))
          ((and (< kind 6) (>= sort 8))
           (make-extension target other source (* 8 (ldb (byte 2 0) sort)) (find-extension kind)))
          ((and (<= 8 kind 11) (= (ash sort -2) 2)) (decode-other-forms address one two))
          ((and (>= kind 8) (< sort 8)) (decode-lanes address one two))
          (t (reject-halves address one two)))))
