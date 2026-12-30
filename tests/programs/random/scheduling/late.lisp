;;;; Random programs of reactors that run late, checked against a model of the clock.

(defpackage :late
  (:use :cl :ves-base/seeded-random :more-random :reactors-parts :late-lines)
  (:import-from :reactors #:write-network #:make-habits #:make-network-program)
  (:import-from :late-model #:run-late-network #:*late-fault-limit* #:*window-milliseconds*)
  (:import-from :late-kit #:prepare-compiler)
  (:export #:write-program #:prepare-compiler))

(in-package :late)

(defun insert-statement (source statements statement)
  "Puts the statement at a place that the source draws."
  (let ((place (draw-inclusive source 0 (length statements))))
    (append (subseq statements 0 place) (list statement) (nthcdr place statements))))

(defun add-late-lines (source statements)
  "By chance work that takes some milliseconds, and by chance a line that sends the time."
  (when (is-chosen source 0.35d0)
    (let ((amount (choose source '(1 2 3 5 9 17 40))))
      (setf statements (insert-statement source statements (make-work-line amount)))))

  (when (is-chosen source 0.4d0)
    (setf statements (insert-statement source statements (make-time-line "notes"))))

  statements)

(defun choose-timer-overruns (source reactor)
  (dolist (reaction (reactor-reactions reactor))
    (when (eq (reaction-trigger reaction) :every)
      (setf (reaction-overrun reaction) (choose source '(nil "drop" "latest" "fault"))))))

(defun write-program (seed)
  (let* ((habits (make-habits :add-lines #'add-late-lines
                              :finish-reactor #'choose-timer-overruns))
         (network (write-network (make-chance seed) habits)))
    (make-network-program network
                          (run-late-network network)
                          :most-faults *late-fault-limit*
                          :window (format nil "~dms" *window-milliseconds*))))
