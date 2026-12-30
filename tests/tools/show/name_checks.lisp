;;;; How ves show takes the names of a project, a question and a function.

(defpackage :name-checks
  (:use :cl :ves-base :checks :shown)
  (:export #:*name-checks*))

(in-package :name-checks)

(defparameter *name-checks*
  '(takes-the-current-folder takes-a-name-with-its-module names-the-nearest-function
    leaves-out-names-with-few-letters-in-common tells-how-to-ask-for-a-reactor
    names-every-question asks-for-a-name says-that-asm-is-not-built keeps-the-old-form
    names-the-library-of-a-c-function))

(defun takes-the-current-folder ()
  (let ((outcome (run-program (list (find-compiler) "show" "ir" "--function" "rise")
                              :folder (join-path (this-folder) "basics") :seconds 60)))
    (check-expected "rise" (outcome-output outcome))))

(defun takes-a-name-with-its-module ()
  (let ((whole (show "ir" "modules" "--function" "Format::Hex::digit")))
    (check-same "the short name" (show "ir" "modules" "--function" "digit") whole)
    (check-line "^Format::Hex::digit\\(nibble: u8 0\\.\\.255\\) = u8 *src/format/hex\\.ves:2$"
                whole)))

(defun names-the-nearest-function ()
  (check-line "^The nearest name is digit_count\\.$"
              (show-refused "ir" "modules" "--function" "digit_coun")))

(defun leaves-out-names-with-few-letters-in-common ()
  (check-same "the last line"
              (last (split-lines (show-refused "ir" "basics" "--function" "pcik")))
              '("The nearest name is pick.")))

(defun tells-how-to-ask-for-a-reactor ()
  (check-line "Basics is a reactor\\. Ask with --reaction Basics\\.$"
              (show-refused "ir" "basics" "--function" "Basics")))

(defun names-every-question ()
  (check-line "WHAT is ir, ast, rows, stack or layout, with --function NAME or --reaction NAME\\.$"
              (show-refused "what" "basics" "--function" "rise")))

(defun asks-for-a-name ()
  (check-line "--function NAME or a reactor with --reaction NAME" (show-refused "ir" "basics")))

(defun says-that-asm-is-not-built ()
  (check-line "ves show asm is not built yet"
              (show-refused "asm" "basics" "--function" "rise")))

(defun keeps-the-old-form ()
  (let ((text (show "basics" "rise")))
    (check-line "\\Arise \\(function \\d*\\)$" text)
    (check-line "^  block " text)))

(defun names-the-library-of-a-c-function ()
  (check-same "the answer"
              (show-refused "ir" "foreign" "--function" "vendor_sum")
              (format nil "ves show: vendor_sum is a C function, and its code comes from ~
                           libvendor.a.~%")))
