;;;; ves show stack: how many bytes a function needs, and on which way down.

(defpackage :stack-checks
  (:use :cl :ves-base :ves-base/patterns :checks :shown)
  (:export #:*stack-checks*))

(in-package :stack-checks)

(defparameter *stack-checks*
  '(writes-no-file-into-the-project adds-the-way-down-up gives-the-figure-of-the-report
    gives-the-frame-of-the-machine-code names-the-host-of-a-placed-function
    says-that-nothing-calls-a-function ends-the-way-at-a-call-of-itself takes-a-reaction
    names-stack-in-the-help))

(defun show-middle (folder)
  (show "stack" folder "--function" "middle"))

(defun read-total (text)
  (first (find-numbers "^ *(\\d+) bytes of stack at its worst, proven" text)))

(defun writes-no-file-into-the-project ()
  (with-copied-project (folder "stack")
    (show-middle folder)
    (check-that "there is no folder build" (not (is-folder (join-path folder "build"))))))

(defun adds-the-way-down-up ()
  (let* ((text (show "stack" "stack" "--function" "middle"))
         (way (subseq text (search "way down:" text)))
         (sizes (find-numbers "^ {6,}(\\d+)  \\S" way)))
    (check-that "there is a way down" sizes)
    (check-same "the sum of the way" (reduce #'+ sizes) (read-total text))))

(defun read-reported-stack (report function)
  "The second word of the line that ends with the function."
  (loop for line in (split-lines report)
        for words = (split-words line)
        when (equal (first (last words)) function)
          return (parse-integer (second words))))

(defun gives-the-figure-of-the-report ()
  (with-copied-project (folder "stack")
    (check-same "the bytes in ves report" (read-reported-stack (report-on folder) "middle")
                (read-total (show-middle folder)))))

(defun compute-frame (code)
  "The bytes that the pushes, the first step down and the place to come back take."
  (let ((pushes (count-if (lambda (line) (find-match "\\bpush\\b" line)) code))
        (step (second (find-match "sub +\\$0x([0-9a-f]+),%rsp" (join-texts code " ")))))
    (+ (* 8 pushes)
       (if step (parse-integer step :radix 16) 0)
       8)))

(defun gives-the-frame-of-the-machine-code ()
  (with-copied-project (folder "stack")
    (let ((text (show-middle folder))
          (frame (compute-frame (read-machine-code (build-copy folder) "middle"))))
      (check-line (format nil "^ *~D  middle  *src/main\\.ves:" frame) text))))

(defun names-the-host-of-a-placed-function ()
  (let ((text (show "stack" "stack" "--function" "small")))
    (check-line "^    It has no code of its own\\. It is placed inside top and Main on start,$"
                text)
    (check-line "^the schedule$" text)
    (check-line "^    \\d+ bytes of stack at its worst, proven\\.$" text)))

(defun says-that-nothing-calls-a-function ()
  (check-line "^    Nothing calls it, so the build holds no code for it\\.$"
              (show "stack" "stack" "--function" "unused")))

(defun ends-the-way-at-a-call-of-itself ()
  (check-line " walk, with the calls that come back  *src/main\\.ves:"
              (show "stack" "stack" "--function" "walk")))

(defun takes-a-reaction ()
  (check-line "^Main on start  *src/main\\.ves:" (show "stack" "stack" "--reaction" "Main")))

(defun names-stack-in-the-help ()
  (check-help "stack"))
