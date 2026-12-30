;;;; The frame of a driver: its command line, its faults, what stops it and its exit code.

(defpackage :ves-base/driver
  (:use :cl :ves-base/faults :ves-base/options)
  (:export #:run-driver))

(in-package :ves-base/driver)

(defconstant interrupt-signal 2)
(defconstant term-signal 15)
(defconstant fault-code 2)

(defvar *is-stopping* nil)

(defun stop-main-thread (signal info context)
  "Unwinds the driver, so that work folders and programs go. A second signal does not disturb that."
  (declare (ignore info context))

  (unless *is-stopping*
    (setf *is-stopping* t)
    (sb-thread:interrupt-thread (sb-thread:main-thread)
                                (lambda ()
                                  (throw 'stopped (+ 128 signal))))))

(defun catch-signals ()
  (sb-sys:enable-interrupt interrupt-signal #'stop-main-thread)
  (sb-sys:enable-interrupt term-signal #'stop-main-thread))

(defun print-help (about options words)
  (format t "~@[~A~%~%~]~@[words: ~A~%~]~A" about words (describe-options options)))

(defun read-arguments (options words)
  "The arguments for the main function, and a complaint if the words of the command line are wrong."
  (handler-case
      (multiple-value-bind (values plain-words)
          (read-options options (rest sb-ext:*posix-argv*))
        (when (and plain-words (null words))
          (fail-words "there is no use for the word ~A" (first plain-words)))

        (if words
            (list* :words plain-words values)
            values))
    (command-line-fault (fault)
      (values nil (princ-to-string fault)))))

(defun call-main (main arguments)
  "Checks that the main function gives an exit code, so that no driver passes by accident."
  (let ((code (apply main arguments)))
    (unless (typep code '(integer 0 255))
      (error "the main function gave ~S, and it has to give an exit code" code))

    code))

(defun report-fault (fault)
  (format *error-output* "fault: ~A~%" (describe-fault fault))

  fault-code)

(defun run-main (main options words)
  (multiple-value-bind (arguments complaint) (read-arguments options words)
    (cond (complaint
           (format *error-output* "~A. --help lists the options.~%" complaint)
           fault-code)
          (t
           (let ((result (call-with-faults (lambda ()
                                             (call-main main arguments)))))
             (if (fault-p result)
                 (report-fault result)
                 result))))))

(defun end-driver (code)
  "Leaves at once, since nothing is left to unwind."
  (let ((is-written (ignore-errors (finish-output) (finish-output *error-output*) t)))
    (sb-ext:exit :code (if is-written code (max code 1)) :abort t)))

(defun end-on-fault (condition hook)
  "Stands in for the debugger that --script turns off, for faults outside of the main function."
  (declare (ignore hook))

  (sb-ext:exit :code (report-fault (note-fault condition))))

(when sb-ext:*invoke-debugger-hook*
  (setf sb-ext:*invoke-debugger-hook* #'end-on-fault))

(defun run-driver (main &key about options words)
  "Calls the main function and ends with the exit code it gives. A fault prints and ends with 2.
main: gets the value of each option as a keyword argument, and the plain words as :words.
about: what the driver does, for --help. options: rows as read-options takes them.
words: what the plain words are. Without it none may come."
  (let ((*print-pretty* nil))
    (catch-signals)

    (end-driver
     (catch 'stopped
       (cond ((member "--help" sb-ext:*posix-argv* :test #'string=)
              (print-help about options words)
              0)
             (t
              (run-main main options words)))))))
