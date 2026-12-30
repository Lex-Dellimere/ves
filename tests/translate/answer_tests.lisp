;;;; The functions of C and those that ves translate makes of them give the same answers.

(defpackage :answer-tests
  (:use :cl :ves-base :checks :parts :random-c :translations))

(in-package :answer-tests)

(defparameter *seeds* '(3 4 6))
(defparameter *functions-for-a-seed* 25)

(defparameter *compared-functions*
  '(("serial" 4) ("light" 1) ("oven" 4) ("pins" 4) ("lock" 6) ("button" 3))
  "Firmware, and how many of its functions can run on this computer.")

(defun test-shapes-give-the-same-answers ()
  (check-same-answers (find-sample "shapes")))

(defun test-types-that-two-files-declare-are-one ()
  "The struct and the enum stand in both files, and calls go across. A state_t is not the same."
  (check-same-answers (find-sample "twice"))
  (check-parts (read-result "src/plan.ves") "var motor: Drive::Motor" "type StateType")
  (check-that "plan.ves has no struct of its own for the motor"
              (not (contains "type Motor" (read-result "src/plan.ves")))))

(defun test-numbers-give-the-same-answers ()
  (check-same-answers (find-sample "numbers")))

(defun test-widths-of-the-computer-give-the-same-answers ()
  "C with no register is for this computer, where a long and a pointer have 64 bits."
  (check-same-answers (find-sample "widths"))
  (check-parts (read-result "src/sizes.ves") "times(a: i32) = i64 {"))

(defun test-widths-are-told ()
  (check-parts (translate-only "widths") "long, size_t and pointers have 64")
  (check-parts (translate-only (join-path "firmware" "light") "light")
               "int, long, size_t and pointers have 32 bits here"))

(defun test-a-line-that-is-no-c-is-told ()
  (write-text (place-result "given/broken.c") "int main( { garbage @@@")
  (check-parts (outcome-output (translate (list (place-result "given"))))
               "broken.c:1: a type has to stand here, so this line is no C"))

(defun test-random-lines-give-the-same-answers ()
  (dolist (seed *seeds*)
    (let ((folder (place-result (format nil "seed_~D" seed))))
      (write-text (join-path folder "random.c") (write-file seed *functions-for-a-seed*))
      (check-same-answers folder :result (format nil "made_~D" seed)))))

(defun test-registers-give-the-same-answers ()
  (check-each (lambda (row)
                (destructuring-bind (name count) row
                  (check-same-answers (find-sample (join-path "firmware" name))
                                      :result name
                                      :compared count)))
              *compared-functions*))

(defun test-a-folder-named-from-here-is-compared ()
  (let ((outcome (translate (list "light" (place-result)) :folder (find-sample "firmware"))))
    (check-same "the exit code" (outcome-code outcome) 0)
    (check-same "the same answers" (read-same-count (outcome-output outcome)) '(1 1))))

(defun test-words-of-cc-are-told ()
  "A file that cc refuses is left out, with the first error that cc names."
  (check-parts (outcome-output (translate (list (find-sample "no_header") (place-result))))
               "cc does not build this file here, so it is not compared: motor.c"
               "motor.c:1:10: fatal error: vendor.h"))

(defun test-another-answer-is-told ()
  (let* ((outcome (translate (list (find-sample "apart") (place-result))))
         (report (outcome-output outcome)))
    (check-same "the exit code" (outcome-code outcome) 1)
    (check-parts report "DIFFERENT Longs::next_long")
    (check-that "the other function gives the same"
                (not (contains "DIFFERENT Longs::next_whole" report)))))

(defun test-functions-beside-a-gap-are-compared ()
  (let ((report (outcome-output (translate (list (find-sample "gaps") (place-result))))))
    (destructuring-bind (same compared) (read-same-count report)
      (check-same "the same answers" same compared)
      (check-that "some are compared, and no more than are whole"
                  (<= 1 compared (first (read-whole-count report)))))))
