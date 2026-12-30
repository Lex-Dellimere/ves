;;;; Running programs: one to its end, or a talk with one that runs.

(defpackage :ves-base/programs
  (:use :cl :ves-base/buckets :ves-base/channels :ves-base/processes :ves-base/texts
        :ves-base/timing)
  (:export #:run-program #:with-program #:start-program #:finish-program #:end-program
           #:program-id #:send-input #:close-input #:read-output-line #:read-output-piece
           #:outcome #:outcome-code #:outcome-signal #:outcome-output #:outcome-errors
           #:outcome-timed-out #:has-succeeded))

(in-package :ves-base/programs)

(defstruct outcome
  "The exit code, or NIL and the signal that ended the program."
  code
  signal
  output
  errors
  timed-out)

(defun has-succeeded (outcome)
  "Whether the program ended by itself with the code 0."
  (eql (outcome-code outcome) 0))

(defun send-input (program input)
  "Sends a text or bytes, and returns once all is sent or the program no longer reads."
  (refill-feed (program-feed program) input)

  (loop while (has-pending-input (program-feed program))
        do (move-bytes program)))

(defun close-input (program)
  "The program finds the end of its input."
  (close-feed (program-feed program)))

(defun read-output-line (program &key seconds)
  "The next line, or NIL at the end. It is a fault if no whole line comes within the seconds."
  (let ((channel (program-output program))
        (longest (add-seconds seconds)))
    (loop
      (let* ((is-at-end (null (channel-descriptor channel)))
             (line (take-line (channel-bucket channel) :is-last is-at-end)))
        (cond ((or line is-at-end)
               (return line))
              ((is-past longest)
               (error "~A gave no line in ~A seconds" (first (program-words program)) seconds)))

        (move-bytes program longest)))))

(defun read-output-piece (program &key seconds)
  "The bytes that are there, NIL at the end, or no bytes when none came within the seconds."
  (let* ((channel (program-output program))
         (bucket (channel-bucket channel))
         (longest (add-seconds seconds)))
    (loop while (and (zerop (bucket-size bucket)) (channel-descriptor channel))
          do (move-bytes program longest)
          until (is-past longest))

    (when (or (channel-descriptor channel) (plusp (bucket-size bucket)))
      (take-content bucket))))

(defun take-output (channel form)
  (let ((bytes (take-content (channel-bucket channel))))
    (ecase form
      (:bytes bytes)
      (:text (decode-text bytes)))))

(defun finish-program (program &key (form :text))
  "Closes the input, waits for the end and returns the outcome. The form is :text or :bytes."
  (setf (feed-is-last (program-feed program)) t)
  (close-finished-feed (program-feed program))

  (loop until (is-finished program)
        do (move-bytes program))

  (make-outcome :code (program-code program)
                :signal (program-signal program)
                :output (take-output (program-output program) form)
                :errors (take-output (program-errors program) form)
                :timed-out (timing-has-run-out (program-timing program))))

(defun call-with-program (function words options)
  (let ((program nil))
    (unwind-protect
         (progn
           (sb-sys:without-interrupts
             (setf program (apply #'start-program words options)))

           (funcall function program))
      (when program
        (end-program program)))))

(defmacro with-program ((program words &rest options) &body body)
  "Binds a running program with an open input. It ends with the body. Options as in run-program."
  `(call-with-program (lambda (,program) ,@body) ,words (list ,@options)))

(defun run-program (words &rest options &key input (form :text) &allow-other-keys)
  "Runs the program to its end and returns its outcome. The options are:
input: a text or bytes, else the program finds the end of its input at once.
folder: where it runs. environment: pairs of a name and a text, or NIL to remove it.
stack: bytes or :unlimited. seconds: then the program and all it started end.
processor-seconds: then the signal 24 ends it. join-errors: the errors go into the output.
handed-descriptor: a descriptor of the driver that the program finds as its number 3.
form: :text or :bytes for both outputs. In a text U+FFFD stands for bytes that are no UTF-8.
take-line, take-piece: get each line or some bytes as they come, and the outcome has no output.
take-error-line, take-error-piece: the same for the errors, but not together with join-errors."
  (let ((start-options (list* :input input options)))
    (remf start-options :form)

    (call-with-program (lambda (program)
                         (finish-program program :form form))
                       words
                       start-options)))
