;;;; What an editor asks of the debugger in ves live, and the events it waits for.

(defpackage :live-debugger
  (:use :cl :ves-base :ves-base/json :checks :made-projects :processes :service)
  (:export #:await-state #:await-pause #:await-text #:is-ended-by
           #:set-stops #:find-named #:read-shown #:read-whole #:read-value #:list-names-of
           #:await-watched #:start-watch #:has-paused
           #:end-with-service))

(in-package :live-debugger)

;;; Events

(defun await-state (service state)
  (await-event service "state"
               :wanted (lambda (given)
                         (equal (read-field given "state") state))))

(defun await-pause (service reason)
  "The event of a stand for this reason."
  (await-event service "state"
               :wanted (lambda (given)
                         (and (equal (read-field given "state") "paused")
                              (equal (read-field given "reason") reason)))))

(defun has-paused (service)
  "Whether an event of a stand waits."
  (find "paused" (list-given service "state")
        :key (lambda (given) (read-field given "state"))
        :test #'string=))

(defun await-text (service words &key (seconds 20))
  "The event of an output with these words."
  (await-event service "output"
               :seconds seconds
               :wanted (lambda (given)
                         (contains words (read-field given "text")))))

(defun is-ended-by (reason)
  "A test for the event of an end."
  (lambda (given)
    (equal (read-field given "reason") reason)))

;;; Stops

(defun set-stops (service &rest lines)
  "The lines are numbers from 0, or objects as make-stop-line gives them. Gives what became of
them."
  (read-field (ask service "stops"
                   "lines" (map 'vector
                                (lambda (line)
                                  (if (integerp line)
                                      (make-stop-line line)
                                      line))
                                lines))
              "lines"))

;;; Values

(defun find-named (values name)
  (or (find name values
            :key (lambda (value) (read-field value "name"))
            :test #'string=)
      (error "~A is not among ~A" name (describe-value values))))

(defun list-names-of (values)
  "Their names, sorted."
  (sort (read-fields values "name") #'string<))

(defun read-shown (values name)
  "The text of the value with this name."
  (read-field (find-named values name) "text"))

(defun read-whole (value)
  "The number that a value shows, or 0 when it shows none."
  (or (parse-integer (find-json value "text") :junk-allowed t)
      0))

(defun read-value (service name &rest names-and-values)
  (read-field (apply #'ask service "read" "name" name names-and-values) "value"))

;;; Watches

(defun start-watch (service name &rest names-and-values)
  "Gives the number of the watch, and its first value."
  (let ((answer (apply #'ask service "watch" "name" name names-and-values)))
    (values (read-field answer "watch")
            (read-field answer "value"))))

(defun find-watched (given watch wanted)
  "The value for this watch in an event, when it is wanted."
  (find-if (lambda (value)
             (and (eql (read-field value "watch") watch)
                  (funcall wanted value)))
           (read-field given "values")))

(defun await-watched (service watch wanted)
  "The first value for the watch that is wanted."
  (let ((given (await-event service "watch"
                            :wanted (lambda (given)
                                      (find-watched given watch wanted))
                            :seconds 10)))
    (find-watched given watch wanted)))

;;; The end

(defun end-with-service (service)
  "Ends the service while a program runs, which has to end with it. The base for test drivers looks
only later, since it would end it too."
  (let ((programs (list-children (service-id service))))
    (check-that "a program runs" programs)
    (end-input service)
    (check-that "the service ends with its input"
                (await (lambda () (not (is-alive (service-id service))))))
    (check-that "its program ends with it"
                (await (lambda () (notany #'is-alive programs)) :seconds 1))))
