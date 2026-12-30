;;;; The compiler of Ves: where it stands and what it says.

(defpackage :ves-base/compiler
  (:use :cl :ves-base/options :ves-base/places :ves-base/texts)
  (:export #:find-compiler #:read-messages #:message #:message-kind #:message-code
           #:message-words #:message-place))

(in-package :ves-base/compiler)

(defstruct message
  "Such as error[V0101]: # is a character, with src/main.ves:1 as the place or NIL."
  kind
  code
  words
  place)

(defun find-compiler ()
  "The path in the environment variable VES, or build/ves of the project."
  (real-path (environment-text "VES" (project-path "build/ves"))))

(defun read-message (line next)
  "The message that starts on the line, or NIL. The next line has its place after the word at."
  (let ((kind (find-if (lambda (kind)
                         (starts-with (concatenate 'string kind "[V") line))
                       '("error" "warning")))
        (end (search "]: " line)))
    (when (and kind end)
      (make-message :kind kind
                    :code (subseq line (1+ (length kind)) end)
                    :words (subseq line (+ end 3))
                    :place (when (and next (starts-with "at " next))
                             (subseq next 3))))))

(defun read-messages (printed)
  "The errors and warnings in what the compiler printed, in their order."
  (loop for (line next) on (split-lines printed)
        for message = (read-message line next)
        when message
          collect message))
