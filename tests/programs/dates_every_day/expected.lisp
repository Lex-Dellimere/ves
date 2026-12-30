;;;; Works out expected.txt of this program with the calendar of Common Lisp.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "../shared/expected")

(defpackage :dates-every-day
  (:use :cl :ves-base :ves-expected))

(in-package :dates-every-day)

(defconstant first-sum #x811C9DC5)
(defconstant day-seconds 86400)
(defconstant unix-start (encode-universal-time 0 0 0 1 1 1970 0))

(defun read-moment (seconds)
  "The year, month, day, hour, minute and second after 1970, and the day of the week from 1."
  (multiple-value-bind (second minute hour day month year day-of-week)
      (decode-universal-time (+ unix-start seconds) 0)
    (values (list year month day hour minute second) (1+ day-of-week))))

(defun sum-decade (decade)
  (let ((total first-sum))
    (dotimes (place 3653 total)
      (let ((day (min (+ (* decade 3653) place) 47481)))
        (multiple-value-bind (fields day-of-week)
            (read-moment (+ (* day day-seconds) (mod (* day 7919) day-seconds)))
          (setf total (apply #'mix-by-prime total (append fields (list day-of-week)))))))))

(defun sum-whole-day ()
  (let ((total first-sum))
    (dotimes (second day-seconds total)
      (setf total (apply #'mix-by-prime total (read-moment (+ 951782400 second)))))))

(defun is-leap (year)
  (and (zerop (mod year 4))
       (or (plusp (mod year 100))
           (zerop (mod year 400)))))

(defun count-month-days (year month)
  (cond ((member month '(4 6 9 11)) 30)
        ((/= month 2) 31)
        ((is-leap year) 29)
        (t 28)))

(defun read-last-second (year month day)
  "The seconds from 1970 to the last second of the day, or NIL if there is no such day."
  (when (<= day (count-month-days year month))
    (- (encode-universal-time 59 59 23 day month year 0) unix-start)))

(defun sum-all-days ()
  "The sum over the days 1 to 31 of 1560 months, and how many of them there are not."
  (let ((total first-sum)
        (missing 0))
    (dotimes (month 1560)
      (loop for day from 1 to 31
            for seconds = (read-last-second (+ 1970 (floor month 12)) (1+ (mod month 12)) day)
            do (unless seconds
                 (incf missing))
               (setf total (mix-by-prime total (or seconds 0)))))

    (list total missing)))

(defun main ()
  (let ((decades (loop for decade below 13
                       collect (sum-decade decade))))
    (write-expected (this-folder)
                    (list (format nil "~{~D ~}" decades)
                          (format nil "~D 0 " (sum-whole-day))
                          (format nil "~{~D ~}" (sum-all-days))))

    0))

(run-driver #'main :about "Writes expected.txt of this program.")
