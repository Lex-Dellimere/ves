;;;; Records between reactors that interrupt each other, which have to arrive whole and in order.

(defpackage :interrupts-records
  (:use :cl :ves-base :ves-base/seeded-random :interrupts-boards :interrupts-budget
        :interrupts-running :interrupts-trials :interrupts-links :interrupts-record-programs)
  (:export #:*records-suite*))

(in-package :interrupts-records)

(defparameter *slots* 16
  "An input holds so many values of a sender that interrupts.")

(defun loses-nothing (link)
  "Whether the reader runs as soon as a value is sent."
  (and (< (link-reader-level link) (link-sender-level link))
       (or (string= (link-overrun link) "drop") (= (link-burst link) 1))))

(defun judge-link (link numbers)
  "What is wrong with the counts of a reader, or NIL."
  (destructuring-bind (count torn unordered before-gap noise) numbers
    (declare (ignore noise))
    (cond
      ((plusp torn) (format nil "~d records are torn" torn))
      ((plusp unordered) (format nil "~d records come out of order" unordered))
      ((and (loses-nothing link) (/= count (count-sent link)))
       (format nil "~d of ~d records arrive" count (count-sent link)))
      ((and (string= (link-overrun link) "drop") (< 0 before-gap *slots*))
       (format nil "the first record is lost after ~d" before-gap)))))

(defun find-numbers (link lines)
  (loop for line in lines
        for words = (split-words line)
        when (and (equal (first words) "link")
                  (= (parse-integer (second words)) (link-number link)))
          return (mapcar #'parse-integer (cddr words))))

(defun judge-links (links lines)
  (loop for link in links
        for numbers = (find-numbers link lines)
        for complaint = (if numbers
                            (judge-link link numbers)
                            "the last record does not arrive")
        when complaint
          collect (format nil "~a, from level ~d to ~d with ~a: ~a"
                          (link-name link) (link-sender-level link) (link-reader-level link)
                          (link-overrun link) complaint)))

(defun read-beats (lines)
  "How often a sender ran."
  (let ((words (split-words (or (first (last lines)) ""))))
    (if (equal (first words) "beats")
        (parse-integer (second words))
        0)))

(defun judge-run (links lines)
  (let ((complaints (judge-links links lines)))
    (make-result :complaint (when complaints
                              (format nil "~{~a~^; ~}" complaints))
                 :count (read-beats lines))))

(defun judge-records (trial compiler folder)
  (let* ((clock (trial-clock trial))
         (links (trial-drawn trial))
         (text (print-record-program (clock-board clock) links))
         (refusal (build-on-board compiler folder (clock-board clock) text)))
    (if refusal
        (make-result :complaint refusal :count 0)
        (judge-run links (run-on-board folder clock)))))

(defun draw-record-trial (seed boards)
  (let ((source (make-chance (format nil "crossing values ~d" seed))))
    (destructuring-bind (clock . links)
        (draw-within-budget (lambda ()
                              (let ((clock (draw-clock source boards)))
                                (cons clock (draw-links source clock))))
                            (lambda (drawn)
                              (find-load (car drawn) (list-timers (cdr drawn)))))
      (make-trial :name (format nil "~d" seed)
                  :place (describe-clock clock)
                  :clock clock
                  :drawn links))))

(defun list-record-trials (first count boards)
  (loop for seed from first
        repeat count
        collect (draw-record-trial seed boards)))

(defparameter *records-suite*
  (make-suite :name "records"
              ;; Some faults show only in programs of seeds past the first ninety.
              :default-count 120
              :list-trials #'list-record-trials
              :judge #'judge-records
              :summary "~d of ~d programs hand all records over whole, in ~
                        ~d runs of their senders"))
