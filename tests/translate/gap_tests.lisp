;;;; What has no counterpart in Ves becomes a gap, and the report names each one.

(defpackage :gap-tests
  (:use :cl :ves-base :ves-base/patterns :checks :translations))

(in-package :gap-tests)

(defun list-marked-gaps (sample)
  "Place and first words of each gap that the sample marks in a comment."
  (loop for name in (list-files (find-sample sample) :pattern "*.c")
        append (loop for line in (split-lines (read-text (join-path (find-sample sample) name)))
                     for number from 1
                     append (loop for (nil reason) in (find-matches "/\\* gap: (.*?) \\*/" line)
                                  collect (list (format nil "~A:~D" name number) reason)))))

(defun list-told-gaps (report)
  "Place and reason of each gap in the report."
  (let ((rest (second (split-text report " to fill by hand, and the build stops until then:"))))
    (mapcar #'rest
            (find-matches "(?m)^  (\\S+:\\d+): (.*)$"
                          (first (split-text rest (format nil "~%~%")))))))

(defun is-told (marked told)
  (destructuring-bind (place start) marked
    (some (lambda (row)
            (and (string= (first row) place)
                 (starts-with start (second row))))
          told)))

(defun check-codes-of-the-result ()
  "Each gap stops the build with the same code, and nothing else does."
  (let* ((outcome (run-program (list (find-compiler) "check" (place-result) "all") :seconds 120))
         (errors (find-matches "(?m)^error\\[(V\\d+)\\]" (outcome-errors outcome))))
    (check-same "the exit code of the check" (outcome-code outcome) 1)
    (check-same-set "codes" (mapcar #'second errors) '("V0225"))))

(defun check-marked-gaps (sample)
  (let* ((outcome (translate (list (find-sample sample) (place-result))))
         (told (list-told-gaps (outcome-output outcome)))
         (marked (list-marked-gaps sample)))
    (check-same "the exit code" (outcome-code outcome) 1)
    (check-same "gaps that the report leaves out"
                (remove-if (lambda (gap) (is-told gap told)) marked)
                '())
    (check-same-set "places" (mapcar #'first told) (mapcar #'first marked))
    (check-codes-of-the-result)))

(defun test-every-gap-is-told-and-no-other ()
  (check-marked-gaps "gaps"))

(defun test-a-callback-leaves-the-rest-of-its-function ()
  "The parameters without a counterpart go, and only the lines that use them become gaps."
  (check-marked-gaps "callback")

  (let ((lines (read-result "src/lines_file.ves")))
    (check-parts lines
                 "first: u32) = none {"
                 "when gap("
                 "state.flags = state.flags +% length"
                 "add_one(add_one(value))"
                 "line_ready: u32 = 1 << 13"
                 "line_mask: u32 = 0x3F << 4")
    (check-that "no context is left" (not (contains "context" lines)))))
