;;;; Statements on the queue of jobs of a group, and on whole groups.

(defpackage :changes-queues
  (:use :cl :ves-base/seeded-random :more-random :routines :changes-model :changes-statements
        :changes-places)
  (:export #:write-queue-change #:write-group-copy))

(in-package :changes-queues)

(defun add-job (group job)
  (setf (group-queue group) (append (group-queue group) (list job))))

(defun write-append (group by)
  (make-simple-statement
   (lambda (state)
     (let ((target (work-out group state)))
       (when (< (length (group-queue target)) 4)
         (add-job target (job-of (work-out by state))))))
   "when length(~a.queue) < 4 {~%    true -> Bounded::append(~a.queue, job_of(~a))~%    ~
    false -> none~%}"
   (expression-text group) (expression-text group) (expression-text by)))

(defun replace-last-job (state group by)
  "The number is read while the last job is out of the queue."
  (let ((target (work-out group state)))
    (when (group-queue target)
      (let ((taken (first (last (group-queue target)))))
        (setf (group-queue target) (butlast (group-queue target)))
        (add-job target (job-of (work-out by state)))
        (add-to-total state (+ (job-count taken) (svref (job-tags taken) 0)))))))

(defun write-take-last (writer group by)
  (let ((name (make-name writer "last"))
        (shown (expression-text group)))
    (make-simple-statement
     (lambda (state) (replace-last-job state group by))
     "when length(~a.queue) > 0 {~%    true -> {~%~
      ~8@t~a = Bounded::take_last(~a.queue)~%~
      ~8@tBounded::append(~a.queue, job_of(~a))~%~
      ~8@tworld.total = world.total +% ~a.count as u64 +% ~a.tags[0] as u64~%~
      ~4@t}~%    false -> none~%}"
     shown name shown shown (expression-text by) name name)))

(defun replace-first-job (state group by)
  (let ((target (work-out group state)))
    (when (group-queue target)
      (let ((held (first (group-queue target)))
            (job (job-of (work-out by state))))
        (setf (group-queue target) (cons job (rest (group-queue target))))
        (add-to-total state (+ (job-count held) (svref (job-tags held) 3)))))))

(defun write-take-first (writer group by)
  (let ((name (make-name writer "first"))
        (shown (expression-text group)))
    (make-simple-statement
     (lambda (state) (replace-first-job state group by))
     "when length(~a.queue) > 0 {~%    true -> {~%~
      ~8@t~a = ~a.queue[0]~%~
      ~8@t~a.queue[0] = job_of(~a)~%~
      ~8@tworld.total = world.total +% ~a.count as u64 +% ~a.tags[3] as u64~%~
      ~4@t}~%    false -> none~%}"
     shown name shown shown (expression-text by) name name)))

(defun write-shortening (group)
  (make-simple-statement
   (lambda (state)
     (let ((target (work-out group state)))
       (setf (group-queue target)
             (subseq (group-queue target) 0 (min 1 (length (group-queue target)))))))
   "when length(~a.queue) > 1 {~%    true -> Bounded::shorten(~a.queue, 1)~%    ~
    false -> none~%}"
   (expression-text group) (expression-text group)))

(defun write-queue-change (writer depth)
  (declare (ignore depth))
  (let* ((group (write-group writer))
         (roll (draw-below (writer-source writer) 4))
         (by (write-number writer)))
    (case roll
      (0 (write-append group by))
      (1 (write-take-last writer group by))
      (2 (write-take-first writer group by))
      (t (write-shortening group)))))

(defun write-group-overwrite (one two)
  (make-simple-statement
   (lambda (state)
     (let ((value (clone-group (work-out two state))))
       (replace-group (work-out one state) value)))
   "~a = ~a" (expression-text one) (expression-text two)))

(defun swap-groups (state one two)
  (let ((kept (clone-group (work-out one state)))
        (value (clone-group (work-out two state))))
    (replace-group (work-out one state) value)
    (replace-group (work-out two state) kept)))

(defun write-group-swap (writer one two)
  (let ((name (make-name writer "kept"))
        (shown (expression-text one))
        (other (expression-text two)))
    (make-simple-statement
     (lambda (state) (swap-groups state one two))
     "~a = ~a~%~a = ~a~%~a = ~a" name shown shown other other name)))

(defun write-group-copy (writer depth)
  (declare (ignore depth))
  (let* ((one (write-group writer))
         (two (write-group writer)))
    (if (is-chosen (writer-source writer) 0.5d0)
        (write-group-overwrite one two)
        (write-group-swap writer one two))))
