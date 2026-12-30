;;;; A restart drops a DMA transfer of secret bytes. The simulator of the Pico 2 looks for them in a
;;;; process of its own.

(defpackage :secret-buffers
  (:use :cl :ves-base :secret-projects)
  (:export #:test-buffers))

(in-package :secret-buffers)

(defparameter *seconds-of-all-runs* 400)

(defun list-complaints (outcome)
  "What the lines with FAIL say, or all that was printed when there is none."
  (or (loop for line in (split-lines (outcome-output outcome))
            when (starts-with "FAIL " line)
              collect (subseq line (length "FAIL ")))
      (list (cut-text (outcome-output outcome) 400))))

(defun test-buffers (compiler)
  (let ((outcome (run-program (list "sbcl" "--script"
                                    (join-path *secrets-folder* "buffer_runs.lisp"))
                              :environment (list (cons "VES" compiler))
                              :seconds *seconds-of-all-runs*
                              :join-errors t)))
    (values (length (list-folders (join-path *secrets-folder* "buffers")))
            (unless (has-succeeded outcome)
              (list-complaints outcome)))))
