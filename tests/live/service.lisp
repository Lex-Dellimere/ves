;;;; Speaks with one ves live: lines of JSON over its standard input and output.

(defpackage :service
  (:use :cl :ves-base :ves-base/json :checks)
  (:import-from :ves-base/channels
                #:feed-descriptor #:refill-feed #:send-some #:has-pending-input)
  (:import-from :ves-base/processes #:program-feed)
  (:import-from :ves-base/system-calls #:find-ready)
  (:export #:service #:with-service #:service-id #:service-events
           #:send-raw #:send-blindly #:make-request #:send-request #:send-together
           #:read-message #:take-message #:await-answer #:request-answer
           #:ask #:ask-refused #:refusal-code
           #:await-event #:await-line #:keep-until #:clear-events #:list-given #:collect-text
           #:end-input #:close-service #:kill-service))

(in-package :service)

(defconstant +usual-stack+ (* 8 1024 1024) "The bytes that Linux gives a program by itself.")
(defconstant +longest-life+ 600 "The seconds after which a service ends in any case.")

(defstruct service
  "Events and answers have come and wait. An answer is kept under the number of its request."
  program
  (request-count 0)
  (events '())
  (answers (make-hash-table))
  is-closed)

(defun service-id (service)
  "The number of its process."
  (program-id (service-program service)))

;;; Messages

(defun send-raw (service input)
  "Sends a text or bytes as they are."
  (send-input (service-program service) input))

(defun send-blindly (service text &key (seconds 20))
  "Sends a text and takes no output meanwhile, as a client with one thread does."
  (let* ((feed (program-feed (service-program service)))
         (descriptor (feed-descriptor feed)))
    (refill-feed feed text)

    (loop while (has-pending-input feed)
          do (unless (find-ready '() (list descriptor) (* 1000 seconds))
               (error "the service took no input in ~D seconds" seconds))

             (send-some feed))))

(defun make-request (service method names-and-values)
  "The line of a request, and its number as the second value."
  (let ((number (incf (service-request-count service))))
    (values (format nil "~A~%"
                    (print-json
                     (make-json-object "id" number
                                       "method" method
                                       "params" (apply #'make-json-object names-and-values))))
            number)))

(defun send-request (service method &rest names-and-values)
  "Gives the number of the request."
  (multiple-value-bind (line number) (make-request service method names-and-values)
    (send-raw service line)

    number))

(defun send-together (service &rest methods)
  "Sends requests without parameters in one write, and gives their numbers."
  (loop for method in methods
        for (line number) = (multiple-value-list (make-request service method '()))
        collect line into lines
        collect number into numbers
        finally (send-raw service (join-texts lines))
                (return numbers)))

(defun read-message (service &key (seconds 20))
  (let ((line (read-output-line (service-program service) :seconds seconds)))
    (unless line
      (error "the service has ended"))

    (parse-json line)))

(defun take-message (service seconds)
  "Reads one message and puts it where it waits."
  (let ((message (read-message service :seconds seconds)))
    (if (find-json message "method")
        (setf (service-events service)
              (append (service-events service) (list message)))
        (setf (gethash (read-field message "id") (service-answers service)) message))))

(defun await-answer (service number &key (seconds 20))
  (let ((answers (service-answers service)))
    (loop until (gethash number answers)
          do (take-message service seconds))

    (prog1 (gethash number answers)
      (remhash number answers))))

(defun request-answer (service method &rest names-and-values)
  "The whole message that answers, with a result or an error."
  (await-answer service (apply #'send-request service method names-and-values)))

(defun ask (service method &rest names-and-values)
  "The result. A refusal is a fault."
  (let ((message (apply #'request-answer service method names-and-values)))
    (multiple-value-bind (result is-there) (find-json message "result")
      (unless is-there
        (error "~A is refused: ~A" method (describe-value (find-json message "error"))))

      result)))

(defun ask-refused (service method &rest names-and-values)
  "The error. A result is a fault."
  (let ((message (apply #'request-answer service method names-and-values)))
    (multiple-value-bind (refusal is-there) (find-json message "error")
      (unless is-there
        (error "~A is not refused: ~A" method (describe-value (find-json message "result"))))

      refusal)))

(defun refusal-code (service method &rest names-and-values)
  (read-field (apply #'ask-refused service method names-and-values) "code"))

;;; Events

(defun await-event (service name &key (wanted (constantly t)) (seconds 20))
  "Takes the first event with this name whose parameters are wanted, and forgets those before it."
  (loop with end = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        do (loop while (service-events service)
                 do (let* ((event (pop (service-events service)))
                           (given (find-json event "params")))
                      (when (and (equal (find-json event "method") name)
                                 (funcall wanted given))
                        (return-from await-event given))))

           (take-message service
                         (max 1/100 (/ (- end (get-internal-real-time))
                                       internal-time-units-per-second)))))

(defun await-line (service)
  "The text of one line, which may come in many parts."
  (join-texts (loop for part = (await-event service "output")
                    collect (read-field part "text")
                    while (find-json part "open"))))

(defun list-given (service name)
  "The parameters of all events with this name that wait."
  (loop for event in (service-events service)
        when (equal (find-json event "method") name)
          collect (find-json event "params")))

(defun keep-until (service name &key (wanted (constantly t)) (seconds 20))
  "Reads until such an event waits, and gives its parameters. It and those before it still wait."
  (loop with end = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        for found = (find-if wanted (list-given service name))
        when found
          return found
        do (take-message service
                         (max 1/100 (/ (- end (get-internal-real-time))
                                       internal-time-units-per-second)))))

(defun clear-events (service)
  (setf (service-events service) '()))

(defun collect-text (service stream)
  "The text of a stream in the events that wait."
  (join-texts (loop for given in (list-given service "output")
                    when (equal (read-field given "stream") stream)
                      collect (read-field given "text"))))

;;; The end

(defun end-input (service)
  "The client goes away. What the service does then is left to be seen."
  (close-input (service-program service)))

(defun close-service (service)
  "Ends its input, on which it has to end with 0. A second call does nothing."
  (unless (service-is-closed service)
    (setf (service-is-closed service) t)
    (check-same "the exit code of the service"
                (outcome-code (finish-program (service-program service)))
                0)))

(defun kill-service (service)
  "Ends the service alone, at once. What it started has to notice that by itself."
  (setf (service-is-closed service) t)
  (sb-posix:kill (service-id service) sb-posix:sigkill))

(defun call-with-service (function &key folder)
  (with-program (program (list (find-compiler) "live")
                         :folder folder
                         :stack +usual-stack+
                         :seconds +longest-life+)
    (let ((service (make-service :program program)))
      (multiple-value-prog1 (funcall function service)
        (close-service service)))))

(defmacro with-service ((service &rest options) &body body)
  "Binds a service, which has to end well after the body. The option folder says where it runs."
  `(call-with-service (lambda (,service) ,@body) ,@options))
