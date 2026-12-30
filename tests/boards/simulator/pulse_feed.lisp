;;;; The periods of the pairs of pins with pulses that DMA feeds, and the lengths that they sent.

(defpackage :pulse-feed
  (:use :cl :words :chip-state :chip-parts :dma-channels :pulses)
  (:export #:attach-pulses #:describe-sent-lengths))

(in-package :pulse-feed)

(defconstant +first-request+ 32)
(defconstant +tolerance+ 1d-12)

(defstruct feed
  "Dues holds the end of the present period for each pair, or NIL. Sent has a list for each pair
that sent something, with its number and the seconds of each pulse, the last first."
  (dues (make-array +slice-count+ :initial-element nil) :type (simple-vector 12))
  (sent '() :type list))

(defun find-sent (feed number)
  "The list of a pair, which is put behind the others when there is none yet."
  (or (assoc number (feed-sent feed))
      (let ((entry (list number)))
        (add-item (feed-sent feed) entry)
        entry)))

(defun end-period (chip feed slice due)
  "A pair that nobody feeds any more stops here. This was the period behind the last item."
  (let* ((number (slice-number slice))
         (period (/ 1 (slice-hertz slice)))
         (request (+ +first-request+ number)))
    (push (/ (find-share slice 0) (slice-hertz slice)) (rest (find-sent feed number)))

    (cond ((is-listened-to chip request)
           (setf (svref (feed-dues feed) number) (+ due period))
           (count-request chip request))
          (t (setf (svref (feed-dues feed) number) nil)))))

(defun pass-slice (chip feed slice now)
  "A compare value counts from the end of the period in which it was written."
  (symbol-macrolet ((due (svref (feed-dues feed) (slice-number slice))))
    (when (and (null due)
               (is-listened-to chip (+ +first-request+ (slice-number slice))))
      (setf due (+ now (/ 1 (slice-hertz slice)))))

    (when (and due (>= now (- due +tolerance+)))
      (end-period chip feed slice due))

    due))

(defun forget-stopped (feed slices)
  (dotimes (number +slice-count+)
    (unless (find number slices :key #'slice-number)
      (setf (svref (feed-dues feed) number) nil))))

(defun pass-time (chip feed now)
  (let ((slices (list-slices chip)))
    (forget-stopped feed slices)

    (find-earliest (loop for slice in slices
                         collect (pass-slice chip feed slice now)))))

(defun describe-sent-lengths (chip)
  "A line for each pair that DMA fed, with the nanoseconds of its pulses."
  (loop for (number . lengths) in (feed-sent (chip-feed chip))
        collect (format nil "pair ~D sent ~{~A~^ ~}"
                        number
                        (loop for seconds in (reverse lengths)
                              collect (write-fixed (* seconds 1d9) 0)))))

(defun attach-pulses (chip)
  (setf (chip-feed chip) (make-feed))
  (add-part chip
            (make-part :key :pwm
                       :reset (lambda () (setf (chip-feed chip) (make-feed)))
                       :pass-time (lambda (now) (pass-time chip (chip-feed chip) now)))))
