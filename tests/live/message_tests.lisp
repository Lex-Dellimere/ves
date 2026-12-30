;;;; What ves live answers to single messages, also to broken ones.

(defpackage :message-tests
  (:use :cl :ves-base :ves-base/json :checks :service))

(in-package :message-tests)

(defun find-board (boards name)
  (find name boards
        :key (lambda (board) (read-field board "name"))
        :test #'string=))

(defun test-hello ()
  (with-service (service)
    (let ((hello (ask service "hello" "protocol" 1))
          (boards (read-field (ask service "boards") "boards")))
      (check-same "the protocol" (read-field hello "protocol") 1)
      (check-same "the state" (read-field hello "state") "idle")
      (check-same "this computer"
                  (read-field (find-board boards "LinuxX86_64") "simulated")
                  nil)
      (check-same "the chip of the board"
                  (read-field (find-board boards "FeatherF405") "family")
                  "STM32F405")
      (check-same "files in the list of boards"
                  (remove-if-not (lambda (name) (contains "." name)) (read-fields boards "name"))
                  '())
      (ask service "ports"))))

(defun make-line (content)
  "The bytes of a text or of a list, with the end of a line."
  (concatenate '(vector (unsigned-byte 8))
               (if (stringp content) (encode-text content) content)
               '(10)))

(defparameter *broken-lines*
  (list "{"
        "[1, 2]"
        "7"
        "{\"id\": 1, \"method\": }"
        '(#xFF #xFE #x00)
        "\"text\""
        (make-string 5000 :initial-element #\})))

(defun check-refused-line (service content)
  "The answer to a line that is no message names no number."
  (send-raw service (make-line content))

  (let ((message (read-message service)))
    (check-same "the number in the answer to a broken line" (read-field message "id") 'null)
    (check-same "its code" (read-field message "error" "code") 1)))

(defun check-empty-lines (service)
  (send-raw service (format nil "~%~C~%  ~%" #\Return))
  (send-raw service (make-line "{\"id\": 90}"))

  (check-same "empty lines and no method"
              (loop repeat 3
                    collect (read-field (read-message service) "error" "code"))
              '(1 1 2)))

(defun check-long-line (service)
  (send-raw service
            (format nil "{\"id\": 91, \"method\": \"hello\", \"params\": \"~A\"}~%"
                    (make-string 20000000 :initial-element #\a)))
  (check-same "a line that is too long" (read-field (read-message service) "error" "code") 1))

(defun test-broken-messages ()
  (with-service (service)
    (dolist (content *broken-lines*)
      (check-refused-line service content))

    (check-empty-lines service)
    (check-same "an unknown method" (refusal-code service "fly") 2)
    (check-same "a path that is no text" (refusal-code service "build" "path" 7) 3)
    (check-same "input without a text" (refusal-code service "input") 3)
    (check-long-line service)

    (send-raw service (make-line "{\"id\": \"a\", \"method\": \"hello\"}"))
    (check-same "an id that is a text" (read-field (read-message service) "id") "a")
    (check-same "the service after all this" (read-field (ask service "hello") "protocol") 1)))

(defun test-requests-out-of-turn ()
  (with-service (service)
    (check-same "run with no build" (refusal-code service "run") 4)
    (check-same "load with no build" (refusal-code service "load") 4)
    (check-same "input with no program" (refusal-code service "input" "text" "a") 4)
    (check-same "a folder that is not there"
                (refusal-code service "build" "path" "/nowhere/at/all")
                6)
    (ask service "stop")
    (check-same "a fault that never was" (ask service "what_happened") (make-json-object))))
