;;;; Counts what passes and what fails, and says it.

(defpackage :ves-base/counting
  (:use :cl :ves-base/faults :ves-base/jobs)
  (:export #:print-line #:make-tally #:tally-good #:tally-bad #:count-good #:count-bad
           #:check-all #:report-tally))

(in-package :ves-base/counting)

(defvar *print-lock* (sb-thread:make-mutex :name "standard output"))

(defstruct tally
  (good 0)
  (bad 0)
  (lock (sb-thread:make-mutex :name "tally")))

(defun print-line (control &rest arguments)
  "Prints a whole line at once, so that those of several jobs do not mix. The arguments are those of
format, and without any the text prints as it is."
  (let ((line (if arguments
                  (apply #'format nil control arguments)
                  control)))
    (sb-thread:with-mutex (*print-lock*)
      (write-line line)
      (finish-output))))

(defun count-good (tally &optional line)
  "Counts what passed, and prints ok and the line if there is one."
  (sb-thread:with-mutex ((tally-lock tally))
    (incf (tally-good tally)))

  (when line
    (print-line "ok ~A" line)))

(defun count-bad (tally line)
  "Counts what failed, and prints FAIL and the line."
  (sb-thread:with-mutex ((tally-lock tally))
    (incf (tally-bad tally)))

  (print-line "FAIL ~A" line))

(defun check-one (check item)
  (let ((complaint (funcall check item)))
    (unless (typep complaint '(or null string))
      (error "a check gives NIL or a complaint, and this one gave ~S" complaint))

    complaint))

(defun check-all (check items &key jobs (name #'princ-to-string))
  "A tally of the items. The check gets one and gives NIL if it is good, else a text that says why.
A fault in a check counts as a failure. name: gives the name of an item for its line."
  (let ((tally (make-tally))
        (complaints (run-jobs (lambda (item)
                                (check-one check item))
                              items
                              :jobs jobs
                              :on-fault (lambda (item fault)
                                          (declare (ignore item))

                                          (format nil "stopped: ~A" (describe-fault fault))))))
    (loop for item in (coerce items 'list)
          for complaint in complaints
          do (if complaint
                 (count-bad tally (format nil "~A ~A" (funcall name item) complaint))
                 (count-good tally)))

    tally))

(defun report-tally (tally words)
  "Prints the last line, such as 12 of 12 programs pass. Returns the exit code, 0 only if something
was counted and nothing failed."
  (let ((all (+ (tally-good tally) (tally-bad tally))))
    (print-line "~D of ~D ~A" (tally-good tally) all words)

    (if (and (plusp all) (zerop (tally-bad tally)))
        0
        1)))
