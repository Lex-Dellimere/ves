;;;; Random values of every number type in the braces of a log line.

(defpackage :logs
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps
        :exact-numbers :logs-judge)
  (:export #:*targets* #:write-program))

(in-package :logs)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxRISCV32" "LinuxRISCV64"))

(defparameter *value-count* 120)

(defparameter *values-in-one-function* 20)

(defparameter *types*
  '("bool" "u8" "u16" "u32" "u64" "i8" "i16" "i32" "i64" "f32" "f64"
    "fixed32" "fraction16" "fraction32"))

;; The build takes no bits for a float that may be those of an infinity or of no number.
(defparameter *helpers*
  "f32_of(raw: u32) = f32 {
    when (raw & 0x7FFF_FFFF) < 0x7F80_0000 {
        true -> bits(raw, f32)
        false -> 0.0
    }
}

f64_of(raw: u64) = f64 {
    when (raw & 0x7FFF_FFFF_FFFF_FFFF) < 0x7FF0_0000_0000_0000 {
        true -> bits(raw, f64)
        false -> 0.0
    }
}

")

(defun draw-truth (source)
  (let ((is-true (is-chosen source 0.5d0)))
    (make-logged :type "bool" :value is-true :raw (if is-true 1 0))))

(defun draw-whole (source type width)
  (let* ((wide (draw-bits source width))
         (narrow-width (draw-range source 1 (1+ width)))
         (narrow (draw-bits source narrow-width))
         (raw (choose source (list 0 1 (1- (ash 1 width)) (ash 1 (1- width))
                                   (1- (ash 1 (1- width))) wide narrow))))
    (make-logged :type type :value (cut-number raw type) :raw raw)))

(defun round-to-places (number places)
  "What round() of Python gives, which keeps the sign of a zero."
  (let* ((scale (expt 10 places))
         (rounded (/ (round (* (abs (rational number)) scale)) scale)))
    (float-sign number (round-to-double rounded))))

(defun draw-few-digits (source)
  (let* ((fraction (draw-uniform source -1 1))
         (size (round-to-double (expt 10 (draw-range source -6 9))))
         (near (* fraction size)))
    (round-to-places near (draw-below source 7))))

(defun draw-raw-float (source type)
  "The bits of a number with few digits, or any bits."
  (if (is-chosen source 0.6d0)
      (find-raw (draw-few-digits source) type)
      (draw-bits source (find-bit-width type))))

(defun is-finite-raw (raw type)
  (if (string= type "f32")
      (/= (ldb (byte 8 23) raw) 255)
      (/= (ldb (byte 11 52) raw) 2047)))

(defun value-of-raw (raw type)
  (if (string= type "f32")
      (single-from-bits raw)
      (double-from-bits raw)))

(defun draw-float (source type)
  (loop for raw = (draw-raw-float source type)
        when (is-finite-raw raw type)
          return (make-logged :type type :value (value-of-raw raw type) :raw raw)))

(defun draw-fraction-value (source type)
  (let* ((width (find-bit-width type))
         (number (draw-whole source (format nil "i~d" width) width)))
    (make-logged :type type :value (logged-value number) :raw (logged-raw number))))

(defun draw-value (source)
  (let ((type (choose source *types*)))
    (cond
      ((string= type "bool") (draw-truth source))
      ((is-whole-type type) (draw-whole source type (find-width type)))
      ((is-float-type type) (draw-float source type))
      (t (draw-fraction-value source type)))))

(defun print-from-bits (type raw is-known)
  "The value out of its bits. Bits that the build can't know add a zero to them."
  (let* ((width (find-bit-width type))
         (bits (if is-known
                   (format nil "~d as u~d" raw width)
                   (format nil "wrap(z +% ~d, u~d)" raw width))))
    (cond
      ((and (is-float-type type) (not is-known)) (format nil "~a_of(~a)" type bits))
      ((is-whole-type type) (format nil "wrap(~a, ~a)" bits type))
      (t (format nil "bits(~a, ~a)" bits type)))))

(defun print-value (logged is-known)
  (let ((type (logged-type logged))
        (raw (logged-raw logged)))
    (if (string= type "bool")
        (format nil "~d == ~a" raw (if is-known "1" "z +% 1"))
        (print-from-bits type raw is-known))))

(defun print-logging (source logged index)
  "The two lines that declare a value and log it."
  (let ((made (print-value logged (is-chosen source 0.5d0))))
    (list (format nil "value~d: ~a = ~a" index (logged-type logged) made)
          (format nil "Log::info(\"{value~d}\")" index))))

(defun print-function (source logged-values start)
  (let ((lines (cons "_ = z"
                     (loop for logged in logged-values
                           for index from start
                           append (print-logging source logged index)))))
    (format nil "tell~d(z: u64) = none {~%~a~%}~%~%" start (indent-lines lines 1))))

(defun list-starts ()
  (loop for start below *value-count* by *values-in-one-function*
        collect start))

(defun print-text (source logged-values)
  (let ((functions (loop for start in (list-starts)
                         for end = (+ start *values-in-one-function*)
                         collect (print-function source (subseq logged-values start end) start)))
        (calls (loop for start in (list-starts)
                     collect (format nil "tell~d(z)" start))))
    (format nil "zero: atomic u32 = 0~%~%~a~{~a~}~a"
            *helpers*
            functions
            (print-reactor (cons "z: u64 = Atomic::read(zero)" calls)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "logs ~d" seed)))
         (logged-values (loop repeat *value-count*
                              collect (draw-value source))))
    (make-program :text (print-text source logged-values)
                  :judge (lambda (lines) (judge-lines logged-values lines)))))
