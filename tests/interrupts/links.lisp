;;;; Senders and readers of random records, each pair with levels, a period and work of its own.

(defpackage :interrupts-links
  (:use :cl :ves-base/seeded-random :interrupts-boards :interrupts-budget)
  (:export #:field-name #:field-type-name #:field-value #:field-last-place
           #:link-number #:link-name #:link-fields #:link-sender-level #:link-reader-level
           #:link-overrun #:link-burst #:link-period #:link-work-rounds #:link-checks-late
           #:link-quiet-rounds #:*rounds-with-values* #:count-sent #:draw-links #:list-timers))

(in-package :interrupts-links)

(defparameter *rounds-with-values* 200)

(defparameter *least-quiet-rounds* 80
  "In these a sender sends nothing, so that its reader empties the input before the last value.")

(defparameter *instructions-of-a-round* 8
  "About so many take one round of spin.")

(defparameter *instructions-of-a-record* 200
  "About so many take making one record and sending it.")

(defparameter *levels* '(0 1 2 3 4 6 7 8 9)
  "The interrupt of the program stands at 5.")

(defparameter *short-work* '(0 0 1/10 1/4))

(defparameter *long-work* '(0 1/10 1/2 2 12)
  "A reader that its sender interrupts may work for longer than the time between two records.")

(defstruct field
  "Its value hangs on the number of the record alone. Only a list has a last place."
  name
  type-name
  value
  last-place)

(defstruct link
  "A sender and its reader. A smaller level is more urgent. The period is in microseconds, and the
work of the reader is counted in periods and in rounds of spin."
  number
  name
  fields
  sender-level
  reader-level
  overrun
  burst
  period
  periods-of-work
  work-rounds
  checks-late
  quiet-rounds)

(defun draw-field (source index)
  (let ((factor (+ 3 (* 2 (draw-below source 100000)))))
    (destructuring-bind (type-name value &optional last-place)
        (ecase (draw-below source 6)
          (0 (list "u8" (format nil "wrap(number *% ~d, u8)" factor)))
          (1 (list "u16" (format nil "wrap(number *% ~d, u16)" factor)))
          (2 (list "u32" (format nil "number *% ~d" factor)))
          (3 (list "u64" (format nil "(number as u64) *% ~d" (* factor #x100000001))))
          (4 (list "bool" "(number & 2) != 0"))
          (5 (let ((last-place (draw-inclusive source 1 12)))
               (list (format nil "[u32; ~d]" (1+ last-place))
                     (format nil "map(0..~d, (at) -> (number ^ wrap(at, u32)) *% ~d)"
                             last-place factor)
                     last-place))))
      (make-field :name (format nil "part~d" index)
                  :type-name type-name
                  :value value
                  :last-place last-place))))

(defun draw-work (source sender-level reader-level)
  (choose source (if (< sender-level reader-level) *long-work* *short-work*)))

(defun count-work-rounds (clock period periods-of-work)
  (floor (* periods-of-work (count-instructions clock period)) *instructions-of-a-round*))

(defun draw-link (source index clock levels)
  (let* ((period (* (clock-period clock) (draw-inclusive source 3 12)))
         (sender-level (choose source levels))
         (reader-level (choose source levels))
         (periods-of-work (draw-work source sender-level reader-level)))
    (make-link :number index
               :name (format nil "~c" (code-char (+ (char-code #\A) index)))
               :fields (loop for place below (draw-inclusive source 1 6)
                             collect (draw-field source place))
               :sender-level sender-level
               :reader-level reader-level
               :overrun (choose source '("drop" "latest"))
               :burst (draw-inclusive source 1 3)
               :period period
               :periods-of-work periods-of-work
               :work-rounds (count-work-rounds clock period periods-of-work)
               :checks-late (choose source '(t nil)))))

(defun find-longest-delay (links)
  "The microseconds that all readers may need for full inputs, with some to spare."
  (loop for link in links
        sum (* 20 (link-periods-of-work link) (link-period link))))

(defun set-quiet-rounds (links)
  (let ((delay (find-longest-delay links)))
    (dolist (link links links)
      (setf (link-quiet-rounds link)
            (+ *least-quiet-rounds* (ceiling delay (link-period link)))))))

(defun draw-links (source clock)
  (let ((levels (choose-some source *levels* (board-timer-levels (clock-board clock)))))
    (set-quiet-rounds (loop for index below (draw-inclusive source 1 3)
                            collect (draw-link source index clock levels)))))

(defun count-sent (link)
  (1+ (* *rounds-with-values* (link-burst link))))

(defun list-timers (links)
  "The timers of the senders. The readers run only as often as records come."
  (loop for link in links
        collect (make-timer :work (* (link-burst link) *instructions-of-a-record*)
                            :period (link-period link))))
