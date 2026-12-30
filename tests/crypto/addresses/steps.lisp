;;;; Follows the watched instructions of a run: the address or the two operands of each step.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :questions (merge-pathnames "../questions.lisp" *load-truename*))
(require :targets (merge-pathnames "../runs/targets.lisp" *load-truename*))
(require :traces (merge-pathnames "../runs/traces.lisp" *load-truename*))
(require :listing (merge-pathnames "listing.lisp" *load-truename*))

(defpackage :steps
  (:use :cl :targets :traces :listing)
  (:import-from :questions #:pack-question)
  (:import-from :ves-base #:decode-text)
  (:import-from :ves-base/patterns #:find-matches)
  (:export #:list-watched-of #:follow-steps))

(in-package :steps)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype word () '(unsigned-byte 64))

(defconstant +flags+ :flags "The key of the status register of Thumb among the columns.")

(defparameter *register*
  "(?:R(\\d\\d)=|x(\\d+)/\\w+ +|\\b(pc) +|(PSR)=)([0-9a-f]+)"
  "The number of a register, or its name, and its value.")

(defun list-words (program target options)
  "The stack stays at one place, which QEMU would choose anew for each run of 64 bit code."
  (append (list "setarch" "-R")
          (find-runner target)
          (when (string= target "LinuxRISCV64")
            (list "-R" "0x100000000"))
          (list "-one-insn-per-tb")
          options
          (list program)))

(defun list-watched-of (program target question)
  "Every instruction of the run that has to be watched."
  (let ((pieces '()))
    (run-logged (list-words program target '("-d" "in_asm,nochain"))
                (pack-question question)
                (lambda (piece)
                  (push piece pieces)))

    (list-watched target (decode-text (apply #'concatenate 'octets (nreverse pieces))))))

(defstruct (columns (:constructor make-columns (size places width)))
  "The bytes of the dump of all registers, and where the value of each stands in it."
  size places width)

(defun find-column (columns register)
  (or (cdr (assoc register (columns-places columns)))
      (error "the dump has no register ~A" register)))

(defun read-columns (dump)
  "The first dump of a run tells the columns of all."
  (let* ((text (decode-text dump))
         (start 0)
         (width 0)
         (places (loop for (whole short long counter status value)
                         in (find-matches *register* text)
                       for place = (search whole text :start2 start)
                       for number = (or short long)
                       do (setf start (+ place (length whole)))
                          (unless status
                            (setf width (length value)))
                       collect (cons (cond (number (parse-integer number))
                                           (counter :counter)
                                           (t +flags+))
                                     (- start (length value))))))
    (make-columns (length dump) places width)))

(declaim (inline read-value))

(defun read-value (octets start size)
  "The value of so many hexadecimal digits."
  (declare (type octets octets)
           (type (unsigned-byte 40) start)
           (type (integer 1 16) size)
           (optimize speed (safety 0)))

  (let ((value 0))
    (declare (type word value))

    (loop for place of-type (unsigned-byte 40) from start below (+ start size)
          for octet = (aref octets place)
          do (setf value (logior (ldb (byte 64 0) (ash value 4))
                                 (if (< octet 58)
                                     (logand 15 (- octet 48))
                                     (logand 15 (- octet 87))))))

    value))

(defun holds-condition (condition flags)
  "Whether a condition of Thumb holds for the flags N, Z, C and V in the highest bits."
  (let* ((is-negative (logbitp 31 flags))
         (is-zero (logbitp 30 flags))
         (has-carry (logbitp 29 flags))
         (has-overflow (logbitp 28 flags))
         (is-at-least (eq is-negative has-overflow))
         (holds (ecase (ash condition -1)
                  (0 is-zero)
                  (1 has-carry)
                  (2 is-negative)
                  (3 has-overflow)
                  (4 (and has-carry (not is-zero)))
                  (5 is-at-least)
                  (6 (and is-at-least (not is-zero))))))
    (if (oddp condition)
        (not holds)
        (and holds t))))

(defun make-step-reader (columns watched)
  "A function that reads one instruction from a dump and gives its address and two values. An
instruction that its condition skips gives zeros."
  (let* ((width (columns-width columns))
         (mask (1- (ash 1 (* 4 width))))
         (first-column (find-column columns (watched-first watched)))
         (second-column (when (watched-second watched)
                          (find-column columns (watched-second watched))))
         (flags-column (when (watched-condition watched)
                         (find-column columns +flags+)))
         (place (watched-place watched))
         (shift (watched-shift watched)))
    (declare (type word mask)
             (type (unsigned-byte 16) first-column)
             (type (integer 1 16) width)
             (type (integer 0 9) shift))

    (lambda (octets start)
      (declare (type octets octets)
               (type (unsigned-byte 32) start))

      (let ((first (read-value octets (+ start first-column) width))
            (second (if second-column
                        (read-value octets (+ start (the (unsigned-byte 16) second-column)) width)
                        0)))
        (cond ((and flags-column
                    (not (holds-condition
                          (watched-condition watched)
                          (read-value octets
                                      (+ start (the (unsigned-byte 16) flags-column))
                                      8))))
               (values place 0 0))
              ((watched-is-division watched)
               (values place first second))
              (t
               (values place (logand mask (+ first (ash second shift))) 0)))))))

(defun make-readers (columns all-watched)
  "The step reader of each instruction by its address."
  (let ((readers (make-hash-table)))
    (dolist (watched all-watched readers)
      (setf (gethash (watched-place watched) readers) (make-step-reader columns watched)))))

(defstruct dumps
  "The bytes of a log that are not read yet. All dumps have the same size."
  (rest (make-array 0 :element-type '(unsigned-byte 8)) :type octets)
  columns
  readers)

(defun find-dump-size (octets is-last)
  "The second dump starts with the same four bytes as the first. nil if it has not come yet."
  (or (and (> (length octets) 8)
           (search octets octets :end1 4 :start2 4))
      (and is-last (length octets))))

(defun learn-columns (dumps all-watched is-last)
  (let* ((octets (dumps-rest dumps))
         (size (find-dump-size octets is-last)))
    (when size
      (let ((columns (read-columns (subseq octets 0 size))))
        (setf (dumps-columns dumps) columns)
        (setf (dumps-readers dumps) (make-readers columns all-watched))))))

(defun read-dumps (dumps take-step)
  "Hands on each whole dump and keeps the rest."
  (declare (type function take-step))

  (let* ((octets (dumps-rest dumps))
         (columns (dumps-columns dumps))
         (size (columns-size columns))
         (counter (or (cdr (assoc :counter (columns-places columns))) (find-column columns 15)))
         (width (columns-width columns))
         (whole (* size (floor (length octets) size))))
    (declare (type (unsigned-byte 32) size counter whole))

    (loop for start of-type (unsigned-byte 32) from 0 below whole by size
          for place = (read-value octets (+ start counter) width)
          do (multiple-value-call take-step
               (funcall (the function (gethash place (dumps-readers dumps))) octets start)))

    (setf (dumps-rest dumps) (subseq octets whole))))

(defun follow-steps (program target question all-watched take-step)
  "Calls take-step with the address and the two values of each step. QEMU writes a dump to a file at
once, and to its own error output in a system call for each register."
  (let ((dumps (make-dumps)))
    (flet ((take (piece is-last)
             (setf (dumps-rest dumps) (concatenate 'octets (dumps-rest dumps) piece))

             (unless (dumps-columns dumps)
               (learn-columns dumps all-watched is-last))

             (when (dumps-columns dumps)
               (read-dumps dumps take-step))))
      (run-logged (list-words program target
                              (list "-D" "/dev/stderr"
                                    "-d" "cpu,nochain"
                                    "-dfilter"
                                    (format nil "~{0x~(~X~)+1~^,~}"
                                            (mapcar #'watched-place all-watched))))
                  (pack-question question)
                  (lambda (piece)
                    (take piece nil)))

      (take #() t)

      (unless (zerop (length (dumps-rest dumps)))
        (error "the last dump of ~A is not whole" program)))))

(provide :steps)
