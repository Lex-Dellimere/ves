;;;; Runs the compiler on a broken project and says whether its answer is a normal one.

(defpackage :broken-answers
  (:use :cl :ves-base :ves-base/patterns :byte-texts)
  (:export #:write-project #:find-odd-answer))

(in-package :broken-answers)

(defparameter *most-processor-seconds* 5)

(defparameter *most-seconds* 60)

(defparameter *most-megabytes* 600)

(defparameter *old-program* "an older program")

(defconstant processor-time-signal 24)

(defstruct answer
  "The limit is a text when the compiler passed one, and then nothing else counts."
  limit
  code
  signal
  said)

(defun write-project (folder files)
  "The files, and an older program that a failed build must not leave behind."
  (when (is-folder folder)
    (delete-folder folder))

  (write-byte-text (join-path folder "build" "program") *old-program*)

  (loop for (name . content) in files
        do (write-byte-text (join-path folder name) content)))

(defun read-megabytes (id)
  "What a process holds in memory, or 0 when it has ended."
  (let ((status (ignore-errors (read-text (format nil "/proc/~d/status" id)))))
    (parse-integer (or (second (find-match "VmRSS:\\s+(\\d+)\\d{3} kB" (or status ""))) "0"))))

(defun watch-memory (program)
  "Waits until the program ends its output. True when it held too much before that."
  (loop for piece = (read-output-piece program :seconds 0.02)
        while piece
        thereis (> (read-megabytes (program-id program)) *most-megabytes*)))

(defun run-compiler (compiler folder)
  (with-program (program (list compiler "build" folder)
                         :processor-seconds *most-processor-seconds*
                         :seconds *most-seconds*)
    (if (watch-memory program)
        (make-answer :limit (format nil "takes more than ~d MB of memory" *most-megabytes*)
                     :said "")
        (let ((outcome (finish-program program)))
          (make-answer :limit (when (outcome-timed-out outcome) "hangs")
                       :code (outcome-code outcome)
                       :signal (outcome-signal outcome)
                       :said (outcome-errors outcome))))))

(defun find-fault (answer)
  (destructuring-bind (&optional whole code place)
      (find-match "fault\\[(V\\d+)\\].* at (\\S+)" (answer-said answer))
    (when whole
      (format nil "fault ~a at ~a" code place))))

(defun find-odd-ending (answer)
  (let ((signal (answer-signal answer))
        (code (answer-code answer)))
    (cond
      ((eql signal processor-time-signal)
       (format nil "takes more than ~d seconds of processor time" *most-processor-seconds*))
      (signal (format nil "ends by signal ~d" signal))
      ((not (member code '(0 1))) (format nil "exit code ~d" code)))))

(defun find-own-error (answer)
  "An error from V9000 on is a fault of the compiler itself. Its first word names a place."
  (destructuring-bind (&optional whole code words)
      (find-match "error\\[(V9\\d+)\\]: (.*)" (answer-said answer))
    (when whole
      (format nil "~a ~a" code (replace-matches "^\\w+" words "")))))

(defun list-whole-errors (answer)
  "The code, the title and the file of each error that has its place on the next line."
  (loop for (nil code title place) in (find-matches "(?m)^error\\[(V\\d+)\\]: (.*)\\nat (.*):\\d+$"
                                                    (answer-said answer))
        collect (list code title place)))

(defun find-odd-form (answer errors)
  (let ((count (length errors)))
    (cond
      ((/= count (length (find-matches "(?m)^error\\[" (answer-said answer))))
       "a message has another form")
      ((not (eq (= (answer-code answer) 1) (plusp count)))
       (format nil "exit code ~d with ~d errors" (answer-code answer) count)))))

(defun find-odd-program (answer folder)
  "What is wrong with the program that a build leaves or fails to write."
  (let* ((path (join-path folder "build" "program"))
         (is-there (is-file path))
         (is-old (and is-there (starts-with *old-program* (read-byte-text path)))))
    (cond
      ((and (eql (answer-code answer) 0) (or (not is-there) is-old)) "no program is written")
      ((and (eql (answer-code answer) 1) is-there (not (environment-text "SKIP_OLD")))
       "a failed build leaves a program"))))

(defun find-odd-title (errors)
  (destructuring-bind (&optional code title place) (first errors)
    (cond
      ((null code) nil)
      ((find-match "^(library|targets|chips|boards)/" place)
       (format nil "~a points into ~a" code place))
      ((find-if (lambda (letter) (< (char-code letter) 32)) title)
       (format nil "~a prints a control character" code)))))

(defun find-odd-answer (compiler folder)
  "NIL for a normal answer, else a short text that names the fault. Then what the compiler said."
  (let* ((answer (run-compiler compiler folder))
         (errors (list-whole-errors answer)))
    (values (or (answer-limit answer)
                (find-fault answer)
                (find-odd-ending answer)
                (find-own-error answer)
                (find-odd-form answer errors)
                (find-odd-program answer folder)
                (find-odd-title errors))
            (answer-said answer))))
