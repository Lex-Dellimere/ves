;;;; The source of one program of worked out functions, and the lines that it has to print.

(defpackage :values-draft
  (:use :cl :ves-base/seeded-random :more-random :numbers-model)
  (:import-from :numbers-text #:print-literal)
  (:export #:draft #:make-draft #:draft-source #:draft-items #:draft-lines #:draft-wanted
           #:draft-places #:draft-others #:new-draft-name #:add-item #:add-body-line
           #:add-atomic #:read-whole-number #:print-held-between #:print-written #:print-seen
           #:show-value #:print-program-text #:find-kind-name #:is-total-kind #:is-checked-kind
           #:is-loop-kind #:kind-rules #:make-kind-rules #:no-answer #:no-answer-name))

(in-package :values-draft)

(define-condition no-answer (error)
  ((name :initarg :name :reader no-answer-name))
  (:documentation "The reference has no answer for the program. The name is that of Python."))

(defstruct kind-rules
  "What a program does with the kinds that are not those of the number model, each a function."
  name
  ;; Whether values of the kind add up to a total.
  is-total
  is-checked
  is-loop
  written
  seen
  ;; Adds the lines that print a value and gives what they print.
  show)

(defstruct draft
  source
  others
  ;; Declarations outside functions, the lines of the reactor and what they print, newest first.
  (items '())
  (lines '())
  (wanted '())
  (places '())
  (count 0))

(defun new-draft-name (draft letters)
  (format nil "~a_at_~d" letters (incf (draft-count draft))))

(defun add-item (draft text)
  (push text (draft-items draft)))

(defun add-body-line (draft text)
  (push text (draft-lines draft)))

(defun find-kind-name (draft kind)
  (if (number-kind-p kind)
      (number-kind-name kind)
      (funcall (kind-rules-name (draft-others draft)) kind)))

(defun is-total-kind (draft kind)
  (if (number-kind-p kind)
      (eq (number-kind-form kind) :whole)
      (funcall (kind-rules-is-total (draft-others draft)) kind)))

(defun is-checked-kind (draft kind)
  "Whether a check line compares values of the kind."
  (if (number-kind-p kind)
      (not (is-float-kind kind))
      (funcall (kind-rules-is-checked (draft-others draft)) kind)))

(defun is-loop-kind (draft kind)
  "Whether a list of the kind stands outside a function for a loop over it."
  (or (number-kind-p kind)
      (funcall (kind-rules-is-loop (draft-others draft)) kind)))

(defun print-written (draft kind value)
  "A value as it stands in the source."
  (if (number-kind-p kind)
      (print-literal value kind)
      (funcall (kind-rules-written (draft-others draft)) draft kind value)))

(defun add-atomic (draft type value)
  (let ((held (new-draft-name draft "seen")))
    (add-item draft (format nil "~a: atomic ~a = ~:[~d~;(~d)~]~%" held type (minusp value) value))

    held))

(defun read-whole-number (draft value bits is-signed)
  "Text that reads a whole number of so many bits from atomic values."
  (if (or (< bits 64)
          (and (= *address-bits* 64) (is-chosen (draft-source draft) 0.7d0)))
      (add-atomic draft (format nil "~a~d" (if is-signed "i" "u") bits) value)
      (let* ((pattern (ldb (byte 64 0) value))
             (high (add-atomic draft "u32" (ash pattern -32)))
             (low (add-atomic draft "u32" (ldb (byte 32 0) pattern)))
             (joined (format nil "(((~a as u64) << 32) | ~a)" high low)))
        (if is-signed
            (format nil "wrap(~a, i64)" joined)
            joined))))

(defun print-held-between (text kind)
  "The text of the base kind, held between the ends of the kind."
  (if (eq kind (find-base-kind kind))
      text
      (format nil "clamp(~a, ~a)" text (number-kind-name kind))))

(defun print-seen-float (draft kind value)
  (let* ((bits (number-kind-bits kind))
         (pattern (read-whole-number draft (find-float-bits value bits) bits nil))
         (sign (ash 1 (1- bits)))
         (base (find-base-kind kind))
         (name (number-kind-name base))
         (text (format nil "bits(min([~a & ~d, ~d]), ~a)"
                       pattern (1- sign) (find-float-bits (number-kind-high base) bits) name)))
    (when (>= (find-float-bits value bits) sign)
      (setf text (format nil "clamp(-~a, ~a)" text name)))

    (print-held-between text kind)))

(defun print-seen-number (draft kind value)
  (let ((text (read-whole-number draft value (number-kind-bits kind) (number-kind-is-signed kind))))
    (when (eq (number-kind-form kind) :scaled)
      (setf text (format nil "bits(~a, ~a)" text (number-kind-name (find-base-kind kind)))))

    (print-held-between text kind)))

(defun print-seen (draft kind value)
  "A value that the program reads as it runs."
  (cond
    ((not (number-kind-p kind))
     (funcall (kind-rules-seen (draft-others draft)) draft kind value))
    ((is-float-kind kind) (print-seen-float draft kind value))
    (t (print-seen-number draft kind value))))

(defun add-print (draft text kind value)
  "The line that prints a value, and gives what it prints."
  (if (is-float-kind kind)
      (let ((bits (number-kind-bits kind)))
        (add-body-line draft (format nil "Show::unsigned(out, bits(~a, u~d))~%" text bits))

        (format nil "~d " (find-float-bits value bits)))
      (let ((shown (if (eq (number-kind-form kind) :scaled)
                       (format nil "bits(~a, i~d)" text (number-kind-bits kind))
                       text))
            (word (if (number-kind-is-signed kind) "number" "unsigned")))
        (add-body-line draft (format nil "Show::~a(out, ~a)~%" word shown))

        (format nil "~d " value))))

(defun show-value (draft text kind value place)
  "Lines that print a value. The place says where the value comes from."
  (let ((printed (if (number-kind-p kind)
                     (add-print draft text kind value)
                     (funcall (kind-rules-show (draft-others draft)) draft text kind value))))
    (add-body-line draft (format nil "Show::line(out)~%"))
    (push printed (draft-wanted draft))
    (push place (draft-places draft))))

(defun print-program-text (draft head)
  (format nil "use Show~%~%~a~{~a~}reactor Main {
    owns out: Stdout = stdout

    on start {
~{~a~}Linux::exit(0)
    }
}
"
          head (reverse (draft-items draft)) (reverse (draft-lines draft))))
