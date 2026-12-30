;;;; Projects that print on their output, built with all messages and run with arguments.

(defpackage :argument-runs
  (:use :cl :ves-base :random-platforms)
  (:import-from :expressions-model #:*fault-limit*)
  (:import-from :compiling #:build-program #:find-program #:find-exit-code)
  (:export #:prepare-folder #:build-program #:read-compiler-words #:run-once #:describe-runs))

(in-package :argument-runs)

(defparameter *seconds-of-a-run* 20)

(defun print-build-file (shared-text platform proof)
  (let* ((targeted (replace-text shared-text "LinuxX86_64" (platform-name platform)))
         (proven (replace-text targeted "proof = Flow" (format nil "proof = ~a" proof)))
         (faults (format nil "limit = ~d, within = 1000s" *fault-limit*)))
    (replace-text proven "limit = 0, within = 1s" faults)))

(defun prepare-folder (folder platform &optional (proof "Flow"))
  "The files of a project beside its main file."
  (when (platform-logs-to-output platform)
    (error "programs that take arguments run only on Linux"))

  (let ((shared (project-path "tests" "programs" "shared")))
    (copy-file (join-path shared "show.ves") (join-path folder "src" "show.ves"))
    (write-text (join-path folder "build.ves")
                (print-build-file (read-text (join-path shared "build.ves")) platform proof))))

(defun read-compiler-words (message most)
  "The kind of the verdict on a program that does not build, and its detail: the code with at most
so many characters of the words. A code from V9000 on is a fault of the compiler itself."
  (let ((found (find "error" (read-messages message) :key #'message-kind :test #'string=)))
    (if (and found (not (starts-with "V9" (message-code found))))
        (values :refused (format nil "~a ~a"
                                 (message-code found)
                                 (cut-text (message-words found) most)))
        (values :broken (subseq message (max 0 (- (length message) 200)))))))

(defun find-fault-line (text start)
  "Where the next line of a fault starts and ends, at or behind the start."
  (loop for place = (search "fault[V" text :start2 start)
          then (search "fault[V" text :start2 (1+ place))
        while place
        do (let* ((first-digit (+ place (length "fault[V")))
                  (end (position-if-not #'digit-char-p text :start first-digit)))
             (when (and end (> end first-digit) (char= (char text end) #\]))
               (let ((newline (position #\Newline text :start end)))
                 (return (values place (if newline (1+ newline) (length text)))))))))

(defun take-fault-lines (text)
  "The text without the lines of its faults, and their count."
  (let ((kept (make-string-output-stream))
        (start 0)
        (count 0))
    (loop
      (multiple-value-bind (place end) (find-fault-line text start)
        (unless place
          (write-string text kept :start start)
          (return (values (get-output-stream-string kept) count)))

        (write-string text kept :start start :end place)
        (incf count)
        (setf start end)))))

(defun run-once (folder platform arguments)
  "The output, the code and the count of faults of one run."
  (let* ((words (append (platform-runner platform)
                        (list (find-program folder))
                        (mapcar (lambda (number) (format nil "~d" number)) arguments)))
         (outcome (run-program words :seconds *seconds-of-a-run*)))
    (if (outcome-timed-out outcome)
        (list "" "timeout" "")
        (multiple-value-bind (others faults) (take-fault-lines (outcome-errors outcome))
          (list (concatenate 'string (outcome-output outcome) others)
                (find-exit-code outcome)
                faults)))))

(defun find-first-difference (wanted got)
  "The number and both lines of the first line that differs, or NIL."
  (loop for number from 1
        for wanted-line in (split-text wanted (string #\Newline))
        for got-line in (split-text got (string #\Newline))
        unless (string= wanted-line got-line)
          return (list number (cut-text wanted-line 80) (cut-text got-line 80))))

(defun describe-runs (arguments wanted got)
  "What differs between two runs, each a list of output, code and faults."
  (let ((difference (find-first-difference (first wanted) (first got))))
    (if difference
        (format nil "arguments ~a line ~d: want ~s, have ~s, ends ~{~a ~a~} ~{~a ~a~}"
                arguments (first difference) (second difference) (third difference)
                (rest wanted) (rest got))
        (format nil "arguments ~a: ends ~{~a ~a~} ~{~a ~a~}, output ~:[shorter~;same~]"
                arguments (rest wanted) (rest got) (string= (first wanted) (first got))))))
