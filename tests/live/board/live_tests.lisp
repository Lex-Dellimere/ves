;;;; ves live with a board at the cable.

(defpackage :live-tests
  (:use :cl :ves-base :ves-base/json :checks :service :live-debugger :played-board :cases))

(in-package :live-tests)

(defun build-light (service)
  (check-that "the build"
              (read-field (ask service "build" "path" *light*) "succeeded")))

(defun list-states (service)
  (read-fields (list-given service "state") "state"))

(defun keep-text (service words)
  "Waits for an output with these words, which may come in pieces. All events stay."
  (keep-until service "output"
              :wanted (lambda (given)
                        (declare (ignore given))
                        (or (contains words (collect-text service "log"))
                            (contains words (collect-text service "output"))))))

(defun check-load (service)
  (check-that "the service tells that the board took the program"
              (some (lambda (event) (contains "took the program" (print-json event)))
                    (service-events service)))
  (check-same "the last two states" (last (list-states service) 2) '("loading" "running")))

(defun check-lists (service)
  (check-that "a board runs its programs itself"
              (find "board" (read-fields (read-field (ask service "boards") "boards") "where")
                    :test #'string=))
  (check-that "the port is that of a Pico 2"
              (find "Pico2" (read-fields (read-field (ask service "ports") "ports") "board")
                    :test #'equal)))

(defun test-live-runs-and-stops ()
  (with-plain-board (board)
    (show-drive board)

    (with-service (service)
      (build-light service)
      (ask service "run")
      (keep-text service "running for 1 s")
      (check-load service)
      (check-lists service)

      (ask service "input" "text" (format nil "faster~%"))
      (check-that "the board gets the input"
                  (await (lambda ()
                           (equalp (played-board-typed board)
                                   (encode-text (format nil "faster~%"))))))

      (ask service "stop")
      (await-event service "ended" :wanted (is-ended-by "stop")))))

(defun test-live-waits-for-a-board ()
  (with-plain-board (board)
    (with-service (service)
      (build-light service)
      (ask service "run")
      (keep-until service "output"
                  :wanted (lambda (given)
                            (contains "Hold BOOTSEL" (read-field given "text")))
                  :seconds 15)
      (ask service "stop")
      (keep-until service "ended" :wanted (is-ended-by "stop"))

      (let ((states (list-states service)))
        (check-that "it was loading" (member "loading" states :test #'string=))
        (check-that "it never ran" (not (member "running" states :test #'string=)))))))
