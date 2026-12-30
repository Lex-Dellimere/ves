;;;; Draws programs with timers, inputs and interrupts with a gap, each with a deadline.

(defpackage :deadlines-writer
  (:use :cl :ves-base)
  (:import-from :more-random #:draw-uniform)
  (:export #:signal-line #:line-name #:line-gap #:line-level #:line-work #:line-sender
           #:line-is-raw #:line-overrun #:line-is-asked
           #:timer #:timer-period #:timer-work #:timer-level #:timer-overrun
           #:part #:part-timers #:part-lines #:part-inputs #:part-outputs
           #:output #:output-name #:output-count
           #:input #:input-name #:input-work #:input-overrun #:input-level
           #:timed-program #:timed-program-lines #:timed-program-timers #:timed-program-parts
           #:timed-program-links #:timed-program-seed
           #:*asked-lines* #:draw-timed-program))

(in-package :deadlines-writer)

(defstruct (signal-line (:conc-name line-))
  "An interrupt with a gap. A timer of the chip sends it at the share of its gap that the sender
says, else another line asks for it."
  name
  gap
  level
  work
  sender
  is-raw
  overrun
  is-asked)

(defstruct timer
  period
  work
  level
  overrun)

(defstruct output
  name
  count)

(defstruct input
  name
  work
  overrun
  level)

(defstruct part
  "What one reactor of a program holds."
  (timers '())
  (lines '())
  (inputs '())
  (outputs '()))

(defstruct timed-program
  lines
  timers
  parts
  links
  seed)

(defparameter *sending-lines* '("timer3" "timer4" "timer5")
  "The interrupts that a timer of the chip can send.")

(defparameter *asked-lines*
  '(("spi1" . 35) ("spi2" . 36) ("usart1" . 37) ("usart2" . 38) ("usart3" . 39))
  "The interrupts that other code asks for, each with its number.")

(defun draw-sender (chance)
  "The share of the gap after which a timer of the chip sends the next interrupt."
  (let* ((share (choose chance '(0.04d0 0.3d0 0.7d0 0.97d0 1.01d0 1.4d0)))
         (spread (draw-uniform chance 0.98d0 1.02d0)))
    (* share spread)))

(defun draw-sent-line (chance name)
  (let* ((gap (choose chance '(500 800 1100 1700 2500 4000 6000)))
         (level (draw-inclusive chance 1 14))
         (work (choose chance '(0 3 10 40)))
         (sender (draw-sender chance))
         (is-raw (< (draw-fraction chance) 0.4d0))
         (overrun (choose chance '(nil nil "drop" "latest"))))
    (make-signal-line :name name
                      :gap gap
                      :level level
                      :work work
                      :sender sender
                      :is-raw is-raw
                      :overrun overrun)))

(defun draw-asked-line (chance name)
  (let* ((gap (choose chance '(900 1700 3000 5000)))
         (level (draw-inclusive chance 1 14))
         (work (choose chance '(0 5 25)))
         (overrun (choose chance '(nil "drop"))))
    (make-signal-line :name name
                      :gap gap
                      :level level
                      :work work
                      :overrun overrun
                      :is-asked t)))

(defun draw-lines (chance)
  "Lines that a timer sends, and lines that the raw ones among them ask for."
  (let* ((names (choose-some chance *sending-lines* (draw-inclusive chance 0 3)))
         (lines (loop for name in names
                      collect (draw-sent-line chance name))))
    (if (some #'line-is-raw lines)
        (let ((asked (choose-some chance
                                  (mapcar #'car *asked-lines*)
                                  (draw-inclusive chance 1 2))))
          (append lines
                  (loop for name in asked
                        collect (draw-asked-line chance name))))
        lines)))

(defun draw-timer (chance period)
  (let* ((work (choose chance '(0 2 10 60 200)))
         (level (choose chance (list nil nil (draw-inclusive chance 0 15))))
         (overrun (choose chance '(nil nil nil "latest" "drop"))))
    (make-timer :period period :work work :level level :overrun overrun)))

(defun draw-timers (chance)
  (let ((periods (choose-some chance
                              '(500 700 1000 1300 2000 3000 5000 7000 10000)
                              (draw-inclusive chance 1 3))))
    (loop for period in periods
          collect (draw-timer chance period))))

(defun append-item (items item)
  (append items (list item)))

(defun share-out (chance parts timers lines)
  "Gives each timer and each line that is not raw to one of the parts."
  (dolist (timer timers)
    (let ((part (choose chance parts)))
      (setf (part-timers part) (append-item (part-timers part) timer))))

  (dolist (line lines)
    (unless (line-is-raw line)
      (let ((part (choose chance parts)))
        (setf (part-lines part) (append-item (part-lines part) line))))))

(defun connect-parts (chance name source target)
  "Gives the source an output and the target the input that hears it."
  (let ((count (choose chance '(1 1 2 4))))
    (setf (part-outputs source)
          (append-item (part-outputs source) (make-output :name name :count count))))

  (let* ((work (choose chance '(0 5 30)))
         (overrun (choose chance '("latest" "drop")))
         (level (choose chance (list nil nil (draw-inclusive chance 0 14)))))
    (setf (part-inputs target)
          (append-item (part-inputs target)
                       (make-input :name name :work work :overrun overrun :level level)))))

(defun draw-links (chance parts)
  "Connects earlier parts to later ones, and gives the names of the links."
  (loop for source in parts
        for index from 0
        append (loop for target in parts
                     for number from 0
                     when (and (< index number)
                               (or (part-timers source) (part-lines source))
                               (< (draw-fraction chance) 0.6d0))
                       collect (let ((name (format nil "~d~d" index number)))
                                 (connect-parts chance name source target)

                                 name))))

(defun draw-timed-program (seed)
  (let* ((chance (make-chance seed))
         (lines (draw-lines chance))
         (timers (draw-timers chance))
         (parts (loop repeat (draw-inclusive chance 1 3)
                      collect (make-part))))
    (share-out chance parts timers lines)

    (make-timed-program :lines lines
                        :timers timers
                        :parts parts
                        :links (draw-links chance parts)
                        :seed seed)))
