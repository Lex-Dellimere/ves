;;;; A program from its start to its end, with all that it starts itself.

(defpackage :ves-base/processes
  (:use :cl :ves-base/channels :ves-base/process-groups :ves-base/system-calls :ves-base/timing)
  (:export #:start-program #:end-program #:program #:program-id #:program-words #:program-feed
           #:program-output #:program-errors #:program-timing #:program-code #:program-signal
           #:is-finished #:move-bytes))

(in-package :ves-base/processes)

(defconstant term-signal 15)
(defconstant kill-signal 9)

(defconstant patience 5 "The seconds that a program has between the end signal and the kill.")

(defconstant quiet-seconds 1
  "How long an output stays open without a byte, when its program has ended and others hold it.")

(defvar *start-lock* (sb-thread:make-mutex :name "start of a program"))

(defstruct program
  "The watcher is a descriptor, and NIL once the program has ended with the code or the signal."
  words
  id
  watcher
  feed
  output
  errors
  timing
  code
  signal)

(defun list-environment (changes)
  "The environment of the driver with the changes, which are pairs of a name and a text or NIL."
  (append (loop for (name . text) in changes
                when text
                  collect (concatenate 'string name "=" text))
          (remove-if (lambda (entry)
                       (assoc (subseq entry 0 (position #\= entry)) changes :test #'string=))
                     (sb-ext:posix-environ))))

(defun call-with-stack-limit (stack function)
  "A program takes the limit over at its start, so the driver holds it for that moment. All starts
take turns, since the limit is one for the whole driver."
  (sb-thread:with-mutex (*start-lock*)
    (if stack
        (let ((former (change-limit 0 +stack+ (if (eq stack :unlimited) +unlimited+ stack))))
          (unwind-protect (funcall function)
            (change-limit 0 +stack+ former)))
        (funcall function))))

(defun spawn-with-ends (words ends folder environment stack handed)
  (destructuring-bind (input output errors) ends
    (call-with-stack-limit stack
                           (lambda ()
                             (spawn-program words
                                            :environment (list-environment environment)
                                            :folder folder
                                            :input input
                                            :output output
                                            :errors errors
                                            :handed handed)))))

(defun join-ends (ends)
  "The errors go where the output goes."
  (list (first ends) (second ends) (second ends)))

(defun refuse-error-takers (take-error-line take-error-piece)
  "Joined errors come with the output, so a function for them alone is a fault."
  (when (or take-error-line take-error-piece)
    (error "join-errors puts the errors into the output, so ~:[take-error-piece~;take-error-line~] ~
            would get none. Leave one of the two out"
           take-error-line)))

(defun start-program (words
                      &key (input :open)
                        folder
                        environment
                        stack
                        join-errors
                        seconds
                        processor-seconds
                        handed-descriptor
                        take-line
                        take-piece
                        take-error-line
                        take-error-piece)
  "The caller has to end it with end-program. with-program does that by itself."
  (when join-errors
    (refuse-error-takers take-error-line take-error-piece))

  (sb-sys:without-interrupts
    (multiple-value-bind (feed output errors ends)
        (open-channels input
                       (choose-taker words take-line take-piece "take-line or take-piece")
                       (choose-taker words take-error-line take-error-piece
                                     "take-error-line or take-error-piece"))
      (let ((id nil))
        (unwind-protect
             (setf id (spawn-with-ends words (if join-errors (join-ends ends) ends)
                                       folder environment stack handed-descriptor))
          (mapc #'close-descriptor ends)

          (unless id
            (close-feed feed)
            (mapc #'close-channel (list output errors))))

        (when processor-seconds
          (change-limit id +processor-seconds+ processor-seconds))

        (make-program :words words
                      :id id
                      :watcher (open-watcher id)
                      :feed feed
                      :output output
                      :errors errors
                      :timing (make-timing :limit (add-seconds seconds)))))))

(defun is-running (program)
  (and (program-watcher program) t))

(defun is-finished (program)
  "Whether the program has ended and nothing more can come from it."
  (not (or (is-running program)
           (channel-descriptor (program-output program))
           (channel-descriptor (program-errors program)))))

(defun take-status (program)
  (setf (program-watcher program) (close-descriptor (program-watcher program)))
  (close-feed (program-feed program))

  (multiple-value-bind (code signal) (collect-status (program-id program))
    (setf (program-code program) code)
    (setf (program-signal program) signal)))

(defun end-session (program)
  "Those that also got the end signal have the same patience."
  (loop with id = (program-id program)
        while (has-members id)
        do (when (is-limit-over (program-timing program))
             (signal-session id kill-signal)
             (return))

           (sleep 1/50)))

(defun note-end (program)
  "What a program leaves behind in its group ends with it."
  (let ((timing (program-timing program)))
    (cond ((eq (timing-stage timing) :asked)
           (take-status program)
           (end-session program))
          (t
           (signal-group (program-id program) kill-signal)
           (take-status program)))

    (start-quiet-limit timing quiet-seconds)))

(defun kill-session (program)
  (signal-session (program-id program) kill-signal)
  (set-stage (program-timing program) :killed quiet-seconds))

(defun move-to-next-stage (program)
  (ecase (timing-stage (program-timing program))
    (:running
     (signal-session (program-id program) term-signal)
     (set-stage (program-timing program) :asked patience))
    (:asked
     (kill-session program))
    (:killed
     (close-channel (program-output program))
     (close-channel (program-errors program)))))

(defun check-limits (program is-quiet)
  (let ((timing (program-timing program)))
    (cond ((is-limit-over timing)
           (when (and (is-running program) (eq (timing-stage timing) :running))
             (setf (timing-has-run-out timing) t))

           (move-to-next-stage program))
          ((and is-quiet (is-quiet-limit-over timing))
           (kill-session program)))))

(defun move-bytes (program &optional longest)
  "One step: waits until something happens, at most to the moment longest, and takes care of it."
  (let* ((feed (program-feed program))
         (channels (list (program-output program) (program-errors program)))
         (watcher (program-watcher program))
         (readers (remove nil (cons watcher (mapcar #'channel-descriptor channels))))
         (writers (and (has-pending-input feed) (list (feed-descriptor feed))))
         (ready (find-ready readers writers (find-wait (program-timing program) longest))))
    (when (and writers (member (first writers) ready))
      (send-some feed))

    (dolist (channel channels)
      (when (member (channel-descriptor channel) ready)
        (read-channel channel)))

    (when (member watcher ready)
      (note-end program))

    (close-finished-feed feed)
    (check-limits program (null ready))))

(defun end-program (program)
  "Ends the program and all it started, if they still run. A second call does nothing."
  (sb-sys:without-interrupts
    (discard-channel (program-output program))
    (discard-channel (program-errors program))
    (close-feed (program-feed program))

    (when (is-running program)
      (move-to-next-stage program))

    (loop until (is-finished program)
          do (move-bytes program))))
