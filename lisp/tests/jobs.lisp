;;;; Checks of jobs side by side and of counting.

(in-package :ves-base-tests)

(define-check "results stand in the order of the jobs"
  (demand-equal (loop for number below 100 collect (* number number))
                (run-jobs (lambda (number)
                            (sleep (/ (mod (* 7 number) 5) 1000))
                            (* number number))
                          (loop for number below 100 collect number)
                          :jobs 8))
  (demand-equal nil (run-jobs #'identity nil)))

(define-check "as many jobs run at a time as allowed, and no more"
  (let ((running 0)
        (most 0)
        (lock (sb-thread:make-mutex)))
    (flet ((change-count (step)
             (sb-thread:with-mutex (lock)
               (incf running step)
               (setf most (max most running)))))
      (run-jobs (lambda (number)
                  (declare (ignore number))

                  (change-count 1)
                  (sleep 1/50)
                  (change-count -1))
                (make-list 30)
                :jobs 3))
    (demand-equal 3 most)))

(define-check "the number of jobs comes from JOBS, else it is 4"
  (flet ((count-in (value)
           (outcome-output (run-small-driver "(format t \"~D\" (count-default-jobs))"
                                             :environment (list (cons "JOBS" value))))))
    (demand-equal "3" (count-in "3"))
    (demand-equal "4" (count-in nil))
    (demand-equal "4" (count-in ""))))

(defun fail-at-37 (number)
  (when (= number 37)
    (error "no luck with ~D" number))

  number)

(define-check "one of 100 jobs fails, and the others run"
  (let* ((done 0)
         (lock (sb-thread:make-mutex))
         (numbers (loop for number below 100 collect number))
         (message (handler-case (run-jobs (lambda (number)
                                            (fail-at-37 number)
                                            (sb-thread:with-mutex (lock)
                                              (incf done)))
                                          numbers)
                    (error (fault)
                      (princ-to-string fault)))))
    (demand-equal 99 done)
    (dolist (part '("1 of 100 jobs failed" "the job 37: no luck with 37" "in fail-at-37"))
      (demand (contains part message) (format nil "~S has ~S in it" message part)))

    (let ((results (run-jobs #'fail-at-37 numbers :on-fault (lambda (item fault)
                                                              (list item (fault-message fault))))))
      (demand-equal '(36 (37 "no luck with 37") 38) (subseq results 36 39)))))

(define-check "a job that uses up its stack or the memory is one that failed"
  (let ((outcome (run-small-driver "
(defun go-down (number)
  (1+ (go-down (1+ number))))

(defun hoard (lists)
  (loop (push (make-array 1000000) lists)))

(defun main ()
  (let ((results (run-jobs (lambda (function) (funcall function 1))
                           (list #'1+ #'go-down #'hoard #'1+)
                           :jobs 1
                           :on-fault (lambda (item fault)
                                       (declare (ignore item))
                                       (subseq (fault-message fault) 0 7)))))
    (print-line \"~S\" results)
    0))

(run-driver #'main)")))
    (demand-equal (format nil "(2 \"Control\" \"Heap ex\" 2)~%") (outcome-output outcome))))

(define-check "no job starts after the time is over"
  (let ((results (run-jobs (lambda (number)
                             (sleep 1/20)
                             number)
                           (loop for number below 1000 collect number)
                           :jobs 2
                           :minutes 1/100)))
    (demand (< 1 (length results) 100) "some of them ran")
    (demand-equal (loop for number below (length results) collect number) results)))

(define-check "what a job prints goes where its caller prints"
  (demand-equal (format nil "from a job~%")
                (with-output-to-string (*standard-output*)
                  (run-jobs (lambda (text) (print-line "~A" text)) '("from a job")))))

(define-check "a tally counts, prints the failures and gives the exit code"
  (let ((code nil))
    (demand-equal (format nil "FAIL odd 3 is odd~%FAIL odd 5 stopped: no luck~%~
                               2 of 4 numbers pass~%")
                  (with-output-to-string (*standard-output*)
                    (setf code (report-tally
                                (check-all (lambda (number)
                                             (cond ((= number 5) (error "no luck"))
                                                   ((oddp number) "is odd")))
                                           '(2 3 4 5)
                                           :name (lambda (number) (format nil "odd ~D" number)))
                                "numbers pass"))))
    (demand-equal 1 code)))

(define-check "a tally without a failure gives 0, and one without anything gives 1"
  (let ((tally (make-tally))
        (code nil))
    (demand-equal (format nil "0 of 0 are good~%")
                  (with-output-to-string (*standard-output*)
                    (setf code (report-tally tally "are good"))))
    (demand-equal 1 code)
    (demand-equal (format nil "ok first~%2 of 2 are good~%")
                  (with-output-to-string (*standard-output*)
                    (count-good tally "first")
                    (count-good tally)
                    (setf code (report-tally tally "are good"))))
    (demand-equal 0 code)))

(define-check "a check that gives neither NIL nor a text is a failure"
  (demand (contains "FAIL 1 stopped: a check gives NIL or a complaint"
                    (with-output-to-string (*standard-output*)
                      (check-all (constantly t) '(1))))
          "T does not pass"))
