;;;; Logs as the board writes them, with times and noise that are good or bad on purpose.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :made-logs
  (:use :cl)
  (:import-from :ves-base #:make-chance #:draw-below #:draw-fraction)
  (:export #:made-log #:made-log-title #:made-log-lines #:made-log-wanted #:list-made-logs))

(in-package :made-logs)

(defstruct (made-log (:constructor make-made-log (title lines wanted)))
  "wanted says whether the times, the noise and the hash unit are good."
  title lines wanted)

(defparameter *first-line* "crypto on the Pico 2, clock 150000000 chip 805325095 warmth 876")

(defconstant +runs+ 1000)
(defconstant +usual-cycles+ 2000000)
(defconstant +stream-words+ 32772)
(defconstant +restart-words+ 36000)
(defconstant +words-in-line+ 6)

(defun list-kind-lines (title cycles)
  (let* ((first (first cycles))
         (distances (loop for one in cycles
                          collect (- one first))))
    (list title
          (format nil "  runs ~D first ~D" (length cycles) first)
          (format nil "  smallest ~D largest ~D" (reduce #'min cycles) (reduce #'max cycles))
          (format nil "  sum ~D squares ~D" (reduce #'+ distances)
                  (reduce #'+ distances :key (lambda (distance) (* distance distance)))))))

(defun list-time-lines (extra chance)
  "The runs with a fresh key take so many cycles more."
  (flet ((draw-runs (more)
           (loop repeat +runs+
                 collect (+ +usual-cycles+ more (draw-below chance 40)))))
    (append (list "function X25519")
            (list-kind-lines " the same key" (draw-runs 0))
            (list-kind-lines " a fresh key each time" (draw-runs extra)))))

(defun make-bit-source (bias stickiness chance)
  "Gives a function for the next bit: a one with the chance bias, or again the bit before."
  (let ((last 0))
    (lambda ()
      (unless (< (draw-fraction chance) stickiness)
        (setf last (if (< (draw-fraction chance) bias) 1 0)))

      last)))

(defun draw-word (draw-bit)
  (loop for place below 32
        sum (ash (funcall draw-bit) place)))

(defun list-word-lines (words)
  (loop while words
        collect (format nil "~(~{~8,'0x~}~)" (loop repeat +words-in-line+
                                                   while words
                                                   collect (pop words)))))

(defun draw-word-lines (count bias stickiness chance)
  (list-word-lines (loop with draw-bit = (make-bit-source bias stickiness chance)
                         repeat count
                         collect (draw-word draw-bit))))

(defun list-noise-lines (bias stickiness chance)
  "A stream and restarts."
  (append (list "noise stream chain 0 distance 25 groups 5462")
          (draw-word-lines +stream-words+ bias stickiness chance)
          (list "noise end least 4800 most 5000 whole 1"
                "noise restarts chain 0 distance 25 starts 1000")
          (draw-word-lines +restart-words+ bias stickiness chance)
          (list "noise end least 0 most 0 whole 1")))

(defun list-made-logs ()
  "Good logs pass, and a leak, poor noise or a broken unit does not."
  (let* ((chance (make-chance 9))
         (fair (list-noise-lines 1/2 0 chance))
         (even (list-time-lines 0 chance))
         (end '("hash unit agrees 1" "the end")))
    (loop for (title wanted times noise last)
            in (list (list "even times, good noise" '(t t t) even fair end)
                     (list "a time that depends on the key" '(nil t t)
                           (list-time-lines 3 chance) fair end)
                     (list "noise with 95 percent ones" '(t nil t)
                           even (list-noise-lines 95/100 0 chance) end)
                     (list "noise that is stuck" '(t nil t)
                           even (list-noise-lines 0 0 chance) end)
                     (list "noise that repeats itself" '(t nil t)
                           even (list-noise-lines 1/2 96/100 chance) end)
                     (list "a hash unit that is wrong" '(t t nil)
                           even fair '("hash unit agrees 0" "the end"))
                     (list "a board that goes away late" '(nil t nil)
                           even fair '("function SHA-256-unit" " the same key")))
          collect (make-made-log title
                                 (append (list *first-line*) times (list "") noise last)
                                 wanted))))

(provide :made-logs)
