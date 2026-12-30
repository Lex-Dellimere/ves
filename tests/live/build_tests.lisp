;;;; Builds that a client of ves live asks for, with their errors and what waits behind them.

(defpackage :build-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :projects :service))

(in-package :build-tests)

(defun has-built (service path &rest names-and-values)
  (read-field (apply #'ask service "build" "path" path names-and-values) "succeeded"))

(defun has-result (message)
  (nth-value 1 (find-json message "result")))

(defun test-errors-of-a-build ()
  (with-service (service)
    (let* ((result (ask service "build" "path" (copy-project "wrong")))
           (first (read-field result "diagnostics" 0)))
      (check-same "a build with an error" (read-field result "succeeded") nil)
      (check-same "the severity" (read-field first "severity") "error")
      (check-same "the code" (read-field first "code") "V0501")
      (check-same "the place" (read-field first "place") (make-place "src/main.ves" 5 16 5 19))
      (check-same "the place of a note"
                  (read-field first "notes" 0 "place" "start")
                  (make-json-object "line" 4 "column" 8)))

    (check-same "the first state"
                (read-field (first (list-given service "state")) "state")
                "building")

    (let ((end (await-event service "state"
                            :wanted (lambda (given)
                                      (equal (read-field given "state") "idle")))))
      (check-same "the end" (read-field end "reason") "failed"))

    (check-same "run after a failed build" (refusal-code service "run") 4)))

(defun test-a-file-in-a-project ()
  (with-service (service)
    (check-that "a file stands for its project"
                (has-built service (join-path (copy-project "ticker") "src/main.ves")))))

(defun build-into-locked-folder (service folder)
  "The result of a build that may not write a program."
  (let ((built (join-path folder "build")))
    (delete-path (join-path built "program"))
    (sb-posix:chmod built #o555)

    (unwind-protect (ask service "build" "path" folder)
      (sb-posix:chmod built #o755))))

(defun test-a-folder-it-cannot-write ()
  (with-service (service)
    (let ((folder (copy-project "one_line")))
      (check-that "a build into the open folder" (has-built service folder))

      (let ((result (build-into-locked-folder service folder)))
        (check-same "a build into a locked folder" (read-field result "succeeded") nil)
        (check-same "the reason"
                    (read-field result "message")
                    "ves can't write build/program in this project")
        (check-same "its errors" (read-field result "diagnostics") #()))

      (check-that "a build after it" (has-built service folder)))))

(defun test-too-much-stack ()
  (with-service (service)
    (let ((result (ask service "build" "path" (copy-project "deep"))))
      (check-same "the build of deep" (read-field result "succeeded") nil)
      (check-same "its errors"
                  (read-fields (read-field result "diagnostics") "code")
                  '("V0424")))))

(defun check-wrong-path-in-shell (path)
  (let ((outcome (run-ves (list "run" path))))
    (check-same "the exit code of ves run with a wrong path" (outcome-code outcome) 1)
    (check-same "what it prints" (outcome-output outcome) "")
    (check-parts (outcome-errors outcome)
                 (format nil "There is no file and no folder at ~A." path))))

(defun test-a-path-that-is-not-there ()
  "A project above a wrong path is another project, and must not be built in its place."
  (let* ((folder (copy-project "one_line"))
         (wrong-path (join-path folder "not/here")))
    (with-service (service)
      (check-same "a path that is not there" (refusal-code service "build" "path" wrong-path) 6)
      (check-that "the project above it stays without a program"
                  (not (is-file (join-path folder "build/program"))))

      (dolist (name '("src" "src/main.ves"))
        (check-that (format nil "a build from ~A" name)
                    (has-built service (join-path folder name)))))

    (check-wrong-path-in-shell wrong-path)))

(defun check-run-behind-build (service folder)
  (let ((build (send-request service "build" "path" folder))
        (run (send-request service "run"))
        (hello (send-request service "hello")))
    (check-same "hello comes through"
                (read-field (await-answer service hello) "result" "state")
                "building")
    (check-that "the build" (read-field (await-answer service build) "result" "succeeded"))
    (check-that "the run that waited" (has-result (await-answer service run)))
    (await-event service "ended")))

(defun check-stop-behind-build (service folder)
  (let* ((build (send-request service "build" "path" folder))
         (run (send-request service "run"))
         (stop (send-request service "stop"))
         (answer (await-answer service build)))
    (check-same "a stopped build" (read-field answer "result" "succeeded") nil)
    (check-same "why it has no program" (read-field answer "result" "stopped") t)
    (await-answer service stop)
    (check-same "the run behind it" (read-field (await-answer service run) "error" "code") 4)))

(defun test-waiting-for-a-build ()
  (with-service (service)
    (let ((folder (copy-project "ticker")))
      (check-run-behind-build service folder)
      (check-stop-behind-build service folder))))
