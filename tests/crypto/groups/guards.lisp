;;;; Counters, replay windows and noise tests against small models written from the standards.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :noise-limits (merge-pathnames "../models/noise_limits.lisp" *load-truename*))
(require :window (merge-pathnames "../models/window.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))

(defpackage :guards-group
  (:use :cl :octets :questions :groups :noise-limits :window :seeded-random))

(in-package :guards-group)

(defconstant +count+ 1)
(defconstant +check-window+ 2)
(defconstant +check-rising+ 3)
(defconstant +check-bits+ 4)
(defconstant +check-words+ 5)
(defconstant +make-nonce+ 6)

(defconstant +counter-step+ 5)

(defparameter *limits-of-bits*
  (loop for tenths from 1 to 10
        collect (find-limits-of-bits tenths)))

(defparameter *limits-of-words*
  (loop for bits from 1 to 8
        collect (find-limits-of-words bits)))

(defun pack-answers (answers)
  "One byte for each answer, 1 for yes."
  (map 'octets (lambda (answer) (if answer 1 0)) answers))

(defstruct counter
  "following is the next number. Those below top are free, and stored is what the flash holds."
  following top stored (is-writable t))

(defun raise-top (counter)
  "Whether a further step of numbers could be stored."
  (let ((raised (min (+ (counter-top counter) +counter-step+) (1- (expt 2 64)))))
    (when (and (> raised (counter-top counter)) (counter-is-writable counter))
      (setf (counter-stored counter) raised)
      (setf (counter-top counter) raised))))

(defun answer-request (counter)
  "The answer to a request for the next number."
  (if (or (< (counter-following counter) (counter-top counter)) (raise-top counter))
      (prog1 (join-octets #(#xA1 #xA2 #xA3 #xA4) (write-big (counter-following counter) 8))
        (incf (counter-following counter)))
      (encode-text "-")))

(defun restart-counter (counter)
  (setf (counter-following counter) (counter-stored counter))
  (setf (counter-top counter) (counter-stored counter)))

(defun run-counter (events stored)
  "What a counter hands out through next (n), reset (r), broken flash (b) and good flash (g)."
  (let ((counter (make-counter :following stored :top stored :stored stored))
        (given '()))
    (loop for event across events
          do (ecase event
               (#\n (push (answer-request counter) given))
               (#\r (restart-counter counter))
               (#\b (setf (counter-is-writable counter) nil))
               (#\g (setf (counter-is-writable counter) t))))

    (join-list (reverse given))))

(defun list-counters (source)
  (loop for index below 200
        for count = (draw-range source 1 60)
        for events = (coerce (choose-many source "nnnnnnnnrbg" count) 'string)
        for stored = (choose source (list 0 7 (- (expt 2 32) 3) (- (expt 2 64) 9)))
        collect (make-question (format nil "counter ~D ~A" index events)
                               +count+
                               (list (encode-text events) (write-wide stored))
                               (run-counter events stored))))

(defun list-taken (window numbers)
  "Tells for each number whether the window takes it."
  (loop for number in numbers
        collect (take-number window number)))

(defun list-rising-numbers (numbers step)
  "Tells for each number whether it is above the last good one by at most a step."
  (loop with last = 0
        for number in numbers
        for is-good = (and (< last number) (<= number (+ last step)))
        when is-good
          do (setf last number)
        collect is-good))

(defun ask-about-window (source index)
  (let* ((base (choose source (list 0 0 100 (expt 2 63) (- (expt 2 64) 200))))
         (highest (+ base 100))
         (numbers (loop repeat 80
                        collect (+ base (draw-below source 200))))
         (sent (apply #'write-wide numbers)))
    (list (make-question (format nil "window ~D" index) +check-window+
                         (list sent)
                         (pack-answers (list-taken (make-window) numbers)))
          (make-question (format nil "window ~D after a reset" index) +check-window+
                         (list sent (write-wide highest))
                         (pack-answers (list-taken (start-window-at highest) numbers))))))

(defun ask-about-rising (source index)
  (let* ((step (choose source '(1 5 50)))
         (first (draw-range source 1 9))
         (later (loop repeat 40
                      for number = (max 0 (+ first (draw-range source -3 9)))
                        then (max 0 (+ number (draw-range source -3 9)))
                      collect number))
         (numbers (cons first later)))
    (make-question (format nil "rising ~D" index) +check-rising+
                   (list (apply #'write-wide numbers) (write-wide step))
                   (pack-answers (list-rising-numbers numbers step)))))

(defun list-windows (source)
  (loop for index below 200
        append (ask-about-window source index)
        collect (ask-about-rising source index)))

(defun ask-about-noise (name work samples quality limits)
  (make-question name work (list samples (make-octets quality))
                 (pack-answers (list-healthy samples limits))))

(defun ask-about-bits (source index)
  (let* ((quality (1+ (mod index 10)))
         (share (choose source '(0.5d0 0.5d0 0.6d0 0.75d0 0.9d0)))
         (samples (make-octets 3000)))
    (dotimes (place (length samples))
      (setf (aref samples place) (if (< (draw-fraction source) share) 1 0)))

    (ask-about-noise (format nil "bits ~D" index) +check-bits+ samples quality
                     (elt *limits-of-bits* (1- quality)))))

(defun ask-about-words (source index)
  (let* ((quality (1+ (mod index 8)))
         (spread (choose source '(2 4 16 200)))
         (samples (make-octets 3000)))
    (dotimes (place (length samples))
      (setf (aref samples place) (draw-below source spread)))

    (ask-about-noise (format nil "words ~D" index) +check-words+ samples quality
                     (elt *limits-of-words* (1- quality)))))

(defun ask-about-stuck-source (source)
  (let ((samples (make-octets 1500)))
    (dotimes (place (length samples))
      (setf (aref samples place) (draw-below source 2)))

    (ask-about-noise "a source that sticks" +check-bits+
                     (join-octets samples (make-octets 50 1) (make-octets 600))
                     10
                     (elt *limits-of-bits* 9))))

(defun list-noise (source)
  (append (loop for index below 40
                collect (ask-about-bits source index)
                collect (ask-about-words source index))
          (list (ask-about-stuck-source source))))

(defun list-nonces (source)
  "The nonces of ChaCha20 and GCM, of CCM and of Ascon, and the shortest."
  (loop for size in '(1 4 5 8)
        for sender = (draw-bytes source size)
        collect (make-question (format nil "nonce of ~D bytes" (+ size 8)) +make-nonce+
                               (list sender)
                               (join-octets sender (make-range 8 1)))))

(defun list-questions ()
  (let ((source (make-chance 1)))
    (append (list-nonces source)
            (list-counters source)
            (list-windows source)
            (list-noise source))))

(defun list-secrets ()
  (list (make-secret "Noise::test"
                     (lambda (filling)
                       (make-probe +check-bits+ (make-filling 8 filling) (make-octets 1))))))

(add-group (make-group "guards"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets))
