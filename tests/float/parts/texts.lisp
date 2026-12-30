;;;; The parts decimal and write: from the digits of a number to a float, and back to a text.
(defpackage :float-texts
  (:use :cl :ves-base :formats :decimals :float-bench :float-cases :float-jobs)
  (:export #:check-decimals #:check-writing))

(in-package :float-texts)

(defparameter *hard-decimals*
  '((0 . 0) (0 . 400) (1 . 0) (1 . 1) (5 . 1) (1 . 400) (1 . 401) (18446744073709551615 . 0)
    (18446744073709551615 . 400) (18446744073709551615 . 255) (9007199254740993 . 0)
    (9007199254740992 . 0) (9007199254740991 . 0) (9007199254740995 . 0) (90071992547409925 . 1)
    (90071992547409935 . 1) (22250738585072011 . 324) (22250738585072014 . 324)
    (22250738585072012 . 324) (49406564584124654 . 340) (24703282292062327 . 340)
    (24703282292062328 . 340) (2470328229206232720 . 342) (2470328229206232721 . 342)
    (16777217 . 0) (16777219 . 0) (167772165 . 1) (70064923216240853 . 62)
    (70064923216240854 . 62) (11754943508222875 . 54) (11754942106924411 . 54)
    (1401298464324817 . 60) (3141592653589793 . 15) (31415926535897932 . 16) (1 . 10) (3 . 1)
    (180 . 0) (1800 . 1) (6929495644600919 . 15) (37455744005952583 . 15) (5 . 324) (2 . 324)
    (3 . 324) (25 . 325) (8191999999999999 . 3) (1448997445238699 . 0) (89255 . 22)
    (10000000000000001 . 16))
  "Digits and how many of them stand behind the point.")

(defun draw-decimal (chance)
  (let* ((digits (draw-word chance))
         (spread (draw-fraction chance)))
    (cons digits
          (cond ((< spread 0.6d0) (draw-inclusive chance 0 20))
                ((< spread 0.95d0) (draw-inclusive chance 0 345))
                (t (draw-inclusive chance 300 345))))))

(defun check-decimals (bench)
  (let* ((chance (start-chance bench 25))
         (count (bench-count bench))
         (drawn (loop repeat count
                      collect (draw-decimal chance)))
         (some-drawn (subseq drawn 0 (floor count 10))))
    (check-with-unit bench
                     "decimals"
                     "compiler"
                     "c8n"
                     (write-pairs bench (append *hard-decimals* drawn))
                     "strtod of C")

    (dolist (form (all-formats))
      (dolist (job (list-jobs "c" (format-size form)))
        (check-against-exact bench job (append *hard-decimals* some-drawn))))))

(defun list-powers (form)
  "The first float of each power."
  (loop for field from 1 below (format-largest-field form)
        collect (ash field (format-fraction-bits form))))

(defun draw-plain (form chance)
  "A float near a decimal with few digits."
  (let ((whole (draw-below chance 1000000)))
    (round-to-bits (/ whole (expt 10 (draw-below chance 7))) form :nearest)))

(defun describe-text (bits text)
  (format nil "0x~(~X~) gives ~A" bits text))

(defun list-badly-written (form values lines)
  (loop for bits in values
        for line in lines
        unless (is-written-well bits form line)
          collect (describe-text bits line)))

(defun list-other-texts (values lines)
  (loop with form = (format-of-size 8)
        for bits in values
        for line in lines
        when (and (is-number bits form) (string/= line (write-shortest bits)))
          collect (format nil "~A, SBCL gives ~A" (describe-text bits line) (write-shortest bits))))

(defun check-lines (bench name form checked values)
  "CHECKED are the first of the values. They are few enough for a check with fractions."
  (let* ((job (make-job :operation #\w :size (format-size form)))
         (title (format nil "~A w~D" name (format-size form)))
         (cases (write-pairs bench (pair-alone values)))
         (lines (split-lines (read-text (ask-program bench name (job-text job) cases)))))
    (note-wrong-lines bench
                      (format nil "~A against fractions" title)
                      (length checked)
                      (list-badly-written form checked lines))

    (unless (= (length lines) (length values))
      (note-result bench
                   (format nil "~A lines" title)
                   (length values)
                   (abs (- (length values) (length lines)))))

    (when (= (format-size form) 8)
      (note-wrong-lines bench
                        (format nil "~A against the digits of SBCL" title)
                        (length values)
                        (list-other-texts values lines)))))

(defun check-writing-in (bench name count)
  (let ((chance (start-chance bench 26)))
    (dolist (form (all-formats))
      (let* ((plain (loop repeat 2000
                          collect (draw-plain form chance)))
             (known (append (hard-values form) (list-powers form) plain))
             (drawn (loop repeat count
                          collect (draw-bits chance (* 8 (format-size form))))))
        (check-lines bench
                     name
                     form
                     (append known (subseq drawn 0 (floor count 10)))
                     (append known drawn))))))

(defun check-writing (bench)
  (check-writing-in bench "compiler" (bench-count bench))
  (check-writing-in bench "library" (floor (bench-count bench) 20)))
