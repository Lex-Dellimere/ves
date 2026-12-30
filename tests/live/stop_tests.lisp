;;;; What ends with a stop, and what ends with the service or its client.

(defpackage :stop-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :processes :projects :service))

(in-package :stop-tests)

(defun list-programs (service)
  "The programs of this part that still run."
  (list-processes-below *work-folder* :except (service-id service)))

(defun await-first-line (service)
  (check-same "the first line" (await-line service) (format nil "busy~%")))

(defun check-answered (service number what)
  (check-that what (nth-value 1 (find-json (await-answer service number) "result"))))

(defun check-idle (service)
  (check-same "the state" (read-field (ask service "hello") "state") "idle"))

(defun check-build (service folder)
  (check-that "a build after it"
              (read-field (ask service "build" "path" folder) "succeeded")))

(defun test-a-stop-ends-everything ()
  "The program, the build behind it and all that waits end, and nothing starts again."
  (with-service (service)
    (start-project service "hang")
    (await-first-line service)

    (let* ((folder (copy-project "hang"))
           (build (send-request service "build" "path" folder))
           (run (send-request service "run"))
           (stop (send-request service "stop")))
      (check-same "the run that waited"
                  (read-field (await-answer service run) "error" "code")
                  4)
      (check-same "the build" (read-field (await-answer service build) "result" "stopped") t)
      (check-answered service stop "the stop")
      (sleep 1)
      (check-same "programs that are left" (list-programs service) '())
      (check-idle service)
      (check-build service folder))

    (ask service "run")
    (ask service "stop")))

(defun check-three-stops (service what)
  (dolist (number (loop repeat 3 collect (send-request service "stop")))
    (check-answered service number what)))

(defun test-each-stop-is-answered ()
  (with-service (service)
    (start-project service "hang")
    (await-first-line service)
    (check-three-stops service "a stop of a program")

    (let ((build (send-request service "build" "path" (copy-project "hang"))))
      (check-three-stops service "a stop of a build")
      (await-answer service build))))

(defun test-a-build-behind-a-stop ()
  (with-service (service)
    (start-project service "hang")
    (await-first-line service)

    (let ((stop (send-request service "stop"))
          (build (send-request service "build" "path" (copy-project "one_line"))))
      (check-answered service stop "the stop")
      (check-that "the build that came later"
                  (read-field (await-answer service build) "result" "succeeded")))

    (ask service "run")

    (let ((end (await-event service "ended"
                            :wanted (lambda (given)
                                      (equal (read-field given "reason") "exit")))))
      (check-same "its end" (read-field end "code") 0))))

(defun test-nothing-is-left-of-a-run ()
  (with-service (service)
    (check-build service (copy-project "one_line"))

    (loop repeat 5
          do (ask service "run")
             (await-event service "ended"))

    (ask service "hello")
    (check-same "processes that the service still has"
                (list-children (service-id service))
                '())))

(defun test-hang ()
  (with-service (service)
    (start-project service "hang")
    (await-first-line service)
    (check-same "a second run" (refusal-code service "run") 4)
    (ask service "stop")
    (check-same "the end" (read-field (await-event service "ended") "reason") "stop")
    (check-same "programs that are left" (list-programs service) '())))

(defun test-flood ()
  (with-service (service)
    (start-project service "flood")

    (loop repeat 200
          do (await-event service "output"))

    (let ((start (get-internal-real-time)))
      (ask service "stop")
      (check-that "a stop comes through within 5 seconds"
                  (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))))

    (check-same "the end" (read-field (await-event service "ended") "reason") "stop")
    (check-idle service)))

;;; The service ends first. Its children are counted before the base for test drivers sees the end,
;;; since that ends them too.

(defun check-end-with-service (service what)
  (check-that (format nil "the service ends, ~A" what)
              (await (lambda () (not (is-alive (service-id service))))))
  (check-that (format nil "its program ends with it, ~A" what)
              (await (lambda () (null (list-programs service))))))

(defun test-a-client-that-does-not-read ()
  (with-service (service)
    (start-project service "flood")
    (sleep 1)
    (kill-service service)
    (check-end-with-service service "flood")))

(defun check-client-that-goes (name way)
  "The way is a function that ends the client."
  (with-service (service)
    (start-project service name)
    (await-event service "output")
    (check-that "the program runs" (list-programs service))
    (funcall way service)
    (check-end-with-service service name)))

(defun test-client-goes-away ()
  (dolist (name '("hang" "children" "flood"))
    (check-client-that-goes name #'end-input)))

(defun test-service-is-killed ()
  (dolist (name '("hang" "children" "flood"))
    (check-client-that-goes name #'kill-service)))
