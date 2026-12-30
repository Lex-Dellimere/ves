;;;; ves show ir: the operations of a function with their ranges and the checks that stay.

(defpackage :ir-checks
  (:use :cl :ves-base :ves-base/patterns :checks :shown)
  (:export #:*ir-checks*))

(in-package :ir-checks)

(defparameter *ir-checks*
  '(prints-the-form-of-the-specification marks-a-check-that-stays counts-proven-checks
    counts-no-proof-about-constants gives-the-range-of-the-message
    narrows-a-value-by-its-row names-the-source-lines-of-drive names-the-source-lines-of-ends
    names-a-value-by-its-operation marks-what-c-gives-as-untrusted
    gives-the-frames-of-a-transform))

(defparameter *made-names*
  '("sum" "difference" "product" "quotient" "rest" "bits" "shifted" "test" "choice" "element"
    "field" "result" "gives" "ret" "check" "stays" "here" "is")
  "Words that the source does not have to hold.")

(defun prints-the-form-of-the-specification ()
  (check-expected "rise" (show "ir" "basics" "--function" "rise")))

(defun marks-a-check-that-stays ()
  (let ((text (show "ir" "basics" "--function" "share"))
        (line (find-line-number "total / parts" (read-main "basics"))))
    (check-line (format nil "^!   check V0502 stays: the divisor is not zero *src/main\\.ves:~D$"
                        line)
                text)
    (check-line "^0 checks were proven when building and 1 stays in the program" text)
    (check-line "^    parts is 1\\.\\.255 here" text)))

(defun counts-proven-checks ()
  "A read inside a larger value has a line of its own."
  (let ((text (show "ir" "basics" "--function" "pick")))
    (check-line "^2 checks were proven when building and 0 stay" text)
    (check-line "^        ret element \\| chosen: u8 0\\.\\.255 " text)))

(defun counts-no-proof-about-constants ()
  "A rule of a record on two constants, and a promise about one."
  (dolist (function '("ends_apart" "three"))
    (check-line "^No check was needed here\\.$" (show "ir" "shapes" "--function" function))))

(defun gives-the-range-of-the-message ()
  "The range is the one that the compiler names when it refuses a narrower type."
  (let ((outcome (run-program (list (find-compiler) "check" "narrow")
                              :folder (this-folder) :join-errors t :seconds 60)))
    (destructuring-bind (&optional whole first last)
        (find-match "(?m)^shared can be anything from (\\d+) to (\\d+)" (outcome-output outcome))
      (check-that "the compiler names a range" whole)
      (check-line (format nil "^    shared: u16 ~A\\.\\.~A = total \\+\\| chosen" first last)
                  (show "ir" "basics" "--reaction" "Basics")))))

(defun narrows-a-value-by-its-row ()
  (check-line "^        motor\\.speed = wanted: u16 0\\.\\.100 "
              (show "ir" "shapes" "--function" "drive")))

(defun names-a-value-by-its-operation ()
  (check-line "^        most\\.2: u8 0\\.\\.255 = when \\(test, test2\\) "
              (show "ir" "shapes" "--function" "ends")))

(defun marks-what-c-gives-as-untrusted ()
  (check-line "^    result: untrusted u32 [0-9.]* = vendor_sum\\(3, 4\\) "
              (show "ir" "foreign" "--reaction" "Main")))

(defun gives-the-frames-of-a-transform ()
  (check-line "^    result: Transform<sensor, world> = Transform::join\\(mount, attitude\\) "
              (show "ir" "turning" "--function" "seen")))

;;; The source line at the right of each line

(defun list-source-words (text)
  "The names and numbers in a line that come from the source."
  (loop for (word) in (find-matches "[A-Za-z_]\\w*|\\d+" text)
        unless (member (string-right-trim "0123456789" word) *made-names* :test #'string=)
          collect word))

(defun holds-word (words line)
  (some (lambda (word) (find-match (format nil "\\b~A\\b" (quote-pattern word)) line))
        words))

(defun check-source-lines (function)
  "Each line of ir names a line of the source that holds one of its words."
  (let ((source (split-lines (read-main "shapes")))
        (count 0))
    (loop for (nil text number) in (find-matches "(?m)^(.*?)\\s+src/[\\w/]+\\.ves:(\\d+)$"
                                                 (show "ir" "shapes" "--function" function))
          for words = (list-source-words text)
          unless (or (null words) (starts-with "!" (string-left-trim " " text)))
            do (incf count)
               (check-that (format nil "line ~A holds a word of ~A" number text)
                           (holds-word words (nth (1- (parse-integer number)) source))))

    (check-that "there are more than three such lines" (> count 3))))

(defun names-the-source-lines-of-drive ()
  (check-source-lines "drive"))

(defun names-the-source-lines-of-ends ()
  "It has rows and a loop that reduces."
  (check-source-lines "ends"))
