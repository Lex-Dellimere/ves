;;;; The devices of the chip that do more than keep their registers, and the lines they raise.

(defpackage :chip-parts
  (:use :cl :words :core-state :chip-state)
  (:export #:part #:make-part #:part-key #:part-reset #:part-read #:part-write
           #:part-follow-write #:part-pass-time
           #:store #:make-store #:stored-address #:stored-offset #:stored-size #:stored-value
           #:stored-kind
           #:add-part #:find-part #:find-earlier #:pass-time-of-parts #:gather-requests
           #:refresh-lines #:finish-exception))

(in-package :chip-parts)

(defstruct (store (:conc-name stored-))
  "A store to a device. Kind says what the address does with the value: 0 stores it, and 1, 2 and 3
flip, set and clear the bits that are 1 in it."
  (address 0 :type word)
  (offset 0 :type word)
  (size 4 :type (member 1 2 4))
  (value 0 :type word)
  (kind 0 :type (mod 4)))

(defstruct part
  "Read takes an offset and gives a word, or NIL when the plain register answers. Write takes a
store and says whether it did all of it. Follow-write takes the offset, the old and the new word of
a plain register and the value written. Pass-time takes the present time and gives the time of the
next event or NIL. Read-lines gives a bit for each interrupt line that is high, and read-requests
one for each DMA request that asks."
  (key :none :type keyword)
  (reset (constantly nil) :type function)
  (read (constantly nil) :type function)
  (write (constantly nil) :type function)
  (follow-write (constantly nil) :type function)
  (pass-time (constantly nil) :type function)
  (read-lines (constantly 0) :type function)
  (read-requests (constantly 0) :type function))

(defun add-part (chip part)
  "Puts a part behind those that the chip has. Time passes for them in this order."
  (add-item (chip-parts chip) part)
  (setf (gethash (part-key part) (chip-part-table chip)) part))

(defun find-part (chip key)
  "The part with a key, or NIL for a device that only keeps its registers."
  (gethash key (chip-part-table chip)))

(defun find-earlier (one two)
  "The earlier of two times, either of which may be NIL."
  (cond ((null one) two)
        ((null two) one)
        (t (min one two))))

(defun pass-time-of-parts (chip now)
  "Lets each part do what is due, and gives the time of the next event or NIL."
  (let ((soonest nil))
    (dolist (part (chip-parts chip) soonest)
      (setf soonest (find-earlier soonest (funcall (part-pass-time part) now))))))

(defun gather-requests (chip)
  (let ((requests 0))
    (declare (type (unsigned-byte 64) requests))

    (dolist (part (chip-parts chip) requests)
      (setf requests (logior requests
                             (the (unsigned-byte 64) (funcall (part-read-requests part))))))))

;;; Interrupt lines

(defun gather-lines (chip)
  (let ((lines 0))
    (declare (type (unsigned-byte 64) lines))

    (dolist (part (chip-parts chip))
      (setf lines (logior lines (the (unsigned-byte 64) (funcall (part-read-lines part))))))

    (the (unsigned-byte 64) (funcall (model-arrange-lines (chip-model chip)) lines))))

(defun raise-lines (exceptions risen)
  (dotimes (line 64)
    (let ((number (+ line 16)))
      (when (and (logbitp line risen)
                 (not (member number (exceptions-active exceptions))))
        (pushnew number (exceptions-pending exceptions))))))

(defun refresh-lines (chip)
  "Makes the exception of each interrupt line pending that has gone high."
  (let* ((lines (gather-lines chip))
         (risen (logandc2 lines (chip-lines chip))))
    (unless (zerop risen)
      (raise-lines (core-exceptions (chip-core chip)) risen))

    (setf (chip-lines chip) lines)))

(defun finish-exception (chip number)
  "An exception whose line is still high when it ends comes again."
  (refresh-lines chip)

  (when (and (>= number 16) (logbitp (- number 16) (chip-lines chip)))
    (pushnew number (exceptions-pending (core-exceptions (chip-core chip))))))
