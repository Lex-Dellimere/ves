;;;; The commands that the scripts of this folder start in a kept image of the simulator.

(defpackage :commands
  (:use :cl)
  (:export #:run-command))

(in-package :commands)

(defparameter *commands*
  '(("run-board" . board-run:run-board)
    ("run-pico" . board-run:run-pico)
    ("serve-debugger" . debug-server:serve-debugger)
    ("run-joined" . joined-boards:run-joined)
    ("run-cable" . cable-run:run-cable)
    ("run-network" . network-run:run-network)
    ("run-pings" . ping-run:run-pings)
    ("run-plain" . plain-run:run-plain)
    ("run-feather" . feather-run:run-feather)
    ("run-program-suite" . program-suite:run-program-suite))
  "Each function gets the words behind the command and a stream, and gives the exit code.")

(defun end-at-signals ()
  "A reader that has left or a key ends the command without a word."
  (sb-sys:enable-interrupt sb-unix:sigpipe :default)
  (sb-sys:enable-interrupt sb-unix:sigint :default)
  (sb-sys:enable-interrupt sb-unix:sigterm :default))

(defun obey (name words)
  "Gives the exit code of a command."
  (let ((command (cdr (assoc name *commands* :test #'string=)))
        (stream (sb-sys:make-fd-stream 1 :output t :buffering :full :external-format :utf-8)))
    (handler-case (prog1 (funcall command words stream)
                    (finish-output stream))
      (options:usage-error (refusal)
        (format *error-output* "~A~%" refusal)
        2))))

(defun run-command ()
  "SBCL has taken its own options out of the words by now."
  (sb-ext:disable-debugger)
  (end-at-signals)

  (destructuring-bind (name . words) (rest sb-ext:*posix-argv*)
    (sb-ext:exit :code (obey name words))))
