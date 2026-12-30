;;;; Programs of other people, and tests that run side by side.

(in-package :card-tests)

(defparameter *program-folders* '("/sbin" "/usr/sbin" "/usr/bin" "/bin"))

(defvar *jobs* 3
  "How many tests run at a time. The largest ones hold several images of 64 MB.")

(defun join-text (&rest parts)
  (format nil "~{~a~}" parts))

(defun find-program (name)
  (or (loop for folder in *program-folders*
            for path = (join-path folder name)
            when (is-file path) return path)
      (error "~a is not installed" name)))

(defun run-checked (words &key input folder (seconds 60))
  "Runs a program that has to end well, and gives the bytes that it wrote."
  (let ((outcome (run-program words :input input :folder folder :seconds seconds :form :bytes)))
    (unless (has-succeeded outcome)
      (error "~a ended with ~a: ~a~a"
             (first words)
             (outcome-code outcome)
             (decode-text (outcome-output outcome))
             (decode-text (outcome-errors outcome))))

    (outcome-output outcome)))

(defun test-each (test items name &optional (jobs *jobs*))
  "Gives for each item what TEST gives: a list of a name and faults. An error counts as a fault."
  (run-jobs test
            items
            :jobs jobs
            :on-fault (lambda (item fault)
                        (list (funcall name item) (list (describe-fault fault))))))
