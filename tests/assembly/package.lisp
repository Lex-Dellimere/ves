;;;; The names that the assembly tests share.

(defpackage :ves-assembly
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:give-up #:catch-giving-up #:run-tool #:spell-hex #:spell-two-lines #:shorten-spaces
           #:write-project-text
           #:find-setup #:setup-tables #:setup-without #:setup-tools #:setup-options #:setup-mark
           #:setup-low-bit #:setup-head #:setup-process #:setup-chip #:setup-touches
           #:setup-others #:setup-call #:setup-end #:setup-end-size #:setup-most #:setup-skip
           #:find-build-text
           #:find-candidates #:find-x86-places
           #:read-table #:table-lines #:make-absolute #:find-names #:list-texts
           #:assemble-cases #:list-accepted #:find-section-place #:spell-command-fault))

(in-package :ves-assembly)

(defun give-up (control &rest arguments)
  "Ends the test with this message and the exit code 1."
  (throw 'given-up (apply #'format nil control arguments)))

(defun catch-giving-up (function)
  "What the function returns, or 1 after the message of give-up."
  (let ((result (catch 'given-up
                  (funcall function))))
    (cond ((stringp result)
           (format *error-output* "~A~%" result)
           1)
          (t result))))

(defun make-absolute (path)
  (if (starts-with "/" path)
      path
      (join-path (sb-posix:getcwd) path)))

(defun run-tool (words &key folder)
  (run-program words :folder folder))

(defun spell-command-fault (words outcome)
  (format nil "~{~A~^ ~} ended with ~A: ~A"
          words (outcome-code outcome) (cut-text (outcome-errors outcome) 2000)))

(defun spell-hex (bytes)
  (format nil "~(~{~2,'0X~}~)" (coerce bytes 'list)))

(defun spell-two-lines (text)
  "The text on a line of its own, unless it has several."
  (if (position #\Newline text)
      text
      (format nil "~%        ~A" text)))

(defun shorten-spaces (text)
  (join-texts (split-words text) " "))
