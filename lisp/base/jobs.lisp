;;;; Jobs side by side, with their results in the order of the jobs.

(defpackage :ves-base/jobs
  (:use :cl :ves-base/faults)
  (:export #:run-jobs #:count-default-jobs))

(in-package :ves-base/jobs)

(defparameter *shared-variables*
  '(*package* *print-pretty* *read-default-float-format* *standard-output* *error-output*)
  "The threads of the jobs take these over from the caller.")

(defstruct work
  function
  items
  results
  deadline
  (next 0)
  (lock (sb-thread:make-mutex :name "next job")))

(defun count-default-jobs ()
  "The number in the environment variable JOBS, or 4."
  (let ((text (sb-ext:posix-getenv "JOBS")))
    (if (or (null text) (string= text ""))
        4
        (max 1 (parse-integer text)))))

(defun is-over (work)
  (let ((deadline (work-deadline work)))
    (or (>= (work-next work) (length (work-items work)))
        (and deadline (>= (get-internal-real-time) deadline)))))

(defun take-index (work)
  "The index of the next job, or NIL when none is left or the time is over."
  (sb-thread:with-mutex ((work-lock work))
    (unless (is-over work)
      (prog1 (work-next work)
        (incf (work-next work))))))

(defun do-jobs (work)
  (loop for index = (take-index work)
        while index
        do (let ((item (aref (work-items work) index)))
             (setf (aref (work-results work) index)
                   (call-with-faults (lambda ()
                                       (funcall (work-function work) item)))))))

(defun start-worker (work)
  (let ((values (mapcar #'symbol-value *shared-variables*)))
    (sb-thread:make-thread (lambda ()
                             (progv *shared-variables* values
                               (do-jobs work)))
                           :name "job")))

(defun stop-worker (thread)
  (when (sb-thread:thread-alive-p thread)
    (ignore-errors (sb-thread:terminate-thread thread)))

  (sb-thread:join-thread thread :default nil))

(defun run-workers (work count)
  (let ((threads nil))
    (unwind-protect
         (progn
           (loop repeat count
                 do (push (start-worker work) threads))

           (mapc #'sb-thread:join-thread threads))
      (mapc #'stop-worker threads))))

(defun list-faults (work)
  (loop for result across (work-results work)
        for item across (work-items work)
        when (fault-p result)
          collect (format nil "the job ~S: ~A" item (describe-fault result))))

(defun handle-faults (work on-fault)
  (let ((results (work-results work)))
    (dotimes (index (work-next work))
      (when (fault-p (aref results index))
        (setf (aref results index)
              (funcall on-fault (aref (work-items work) index) (aref results index)))))))

(defun run-jobs (function items &key jobs (minutes 0) on-fault)
  "The results of the function for each item, in the order of the items.
jobs: how many run at a time, NIL for JOBS or 4. A job runs in a thread of its own, which sees the
global value of a special variable.
minutes: then no job starts any more, and the list ends with the last that did. 0 is no limit.
on-fault: gets the item and the fault, and gives the result. Without it all jobs run, and then one
error names each that failed."
  (check-type jobs (or null (integer 1)))

  (let* ((vector (coerce items 'vector))
         (count (min (or jobs (count-default-jobs)) (length vector)))
         (work (make-work :function function
                          :items vector
                          :results (make-array (length vector) :initial-element nil)
                          :deadline (when (plusp minutes)
                                      (+ (get-internal-real-time)
                                         (* minutes 60 internal-time-units-per-second))))))
    (run-workers work count)

    (if on-fault
        (handle-faults work on-fault)
        (let ((faults (list-faults work)))
          (when faults
            (error "~D of ~D jobs failed~{~%~A~}" (length faults) (work-next work) faults))))

    (coerce (subseq (work-results work) 0 (work-next work)) 'list)))
