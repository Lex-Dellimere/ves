;;;; Programs that run under ves live: what they print and read, and how they end by themselves.

(defpackage :run-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :processes :projects :service))

(in-package :run-tests)

(defun await-text (service)
  (read-field (await-event service "output") "text"))

(defun check-end (service reason code)
  (let ((end (await-event service "ended")))
    (check-same "the reason of the end" (read-field end "reason") reason)
    (check-same "its code" (read-field end "code") code)))

(defun check-log (service)
  (keep-until service "ended")
  (check-same "the log"
              (collect-text service "output")
              (format nil "~{count ~D~%~}" '(1 2 3 4 5)))
  (check-that "the times rise"
              (apply #'<= (read-fields (list-given service "output") "time"))))

(defun test-output-and-end ()
  (with-service (service)
    (start-project service "ticker")
    (check-end service "exit" 3)
    (check-same "the state after the end"
                (read-field (await-event service "state") "state")
                "idle")

    (ask service "run")
    (check-log service)
    (await-event service "ended")))

(defun test-input ()
  (with-service (service)
    (start-project service "echo")

    (let ((prompt (await-event service "output")))
      (check-same "a line with no end" (read-field prompt "text") "name: ")
      (check-same "that it goes on" (read-field prompt "open") t))

    (dolist (line (list "Ada" "a \"quoted\" é"))
      (let ((given (format nil "~A~%" line)))
        (ask service "input" "text" given)
        (check-same "what the program wrote back" (await-text service) given)))

    (ask service "stop")
    (check-same "input after the end" (refusal-code service "input" "text" "late") 4)))

(defun send-in-pieces (service text size)
  (loop for start from 0 below (length text) by size
        do (ask service "input" "text" (subseq text start (min (length text) (+ start size))))))

(defun collect-output (service size)
  "The text of so many letters that the program prints."
  (loop with parts = '()
        with count = 0
        while (< count size)
        do (let ((text (await-text service)))
             (push text parts)
             (incf count (length text)))
        finally (return (join-texts (reverse parts)))))

(defun test-much-input ()
  (with-service (service)
    (start-project service "echo")
    (await-event service "output")

    (let ((text (format nil "~{~7,'0D~%~}" (loop for number below 50000 collect number))))
      (send-in-pieces service text 40000)
      (check-that "400 KB of input come back"
                  (string= (collect-output service (length text)) text)))))

(defun test-input-of-a-client-that-reads-nothing-meanwhile ()
  (with-service (service)
    (start-project service "echo")
    (await-event service "output")

    (let ((text (format nil "~{~7,'0D~%~}" (loop for number below 50000 collect number))))
      (loop for start from 0 below (length text) by 40000
            for piece = (subseq text start (+ start 40000))
            do (send-blindly service (make-request service "input" (list "text" piece))))

      (check-that "400 KB of input come back"
                  (string= (collect-output service (length text)) text)))))

(defun test-a-program-that-reads-nothing ()
  (with-service (service)
    (start-project service "unread")

    (let* ((text (make-string 200000 :initial-element #\x))
           (codes (loop repeat 8
                        for answer = (request-answer service "input" "text" text)
                        when (find-json answer "error" "code")
                          collect it)))
      (check-same "a refusal once the program is far behind" (first codes) 4))

    (ask service "stop")))

(defun test-fault ()
  (with-service (service)
    (start-project service "fault")

    (let ((fault (await-event service "fault"))
          (place (make-place "src/main.ves" 5 25 5 40)))
      (check-same "the code" (read-field fault "code") "V0504")
      (check-same "the place" (read-field fault "place") place)
      (check-end service "fault" 1)

      (let ((state (await-event service "state")))
        (check-same "the state" (read-field state "state") "faulted")
        (check-same "its place" (read-field state "place") place)))

    (check-same "why"
                (read-field (ask service "what_happened") "fault" "sentence")
                "An index was outside its list.")
    (ask service "run")
    (check-same "the fault of an earlier run" (ask service "what_happened") (make-json-object))
    (await-event service "ended")))

(defun test-restarts ()
  (with-service (service)
    (start-project service "restart")
    (check-same "the end" (read-field (await-event service "ended") "reason") "fault")
    (ask service "run")
    (await-event service "ended")))

(defun test-a-signal ()
  (with-service (service)
    (start-project service "hang")
    (check-same "the first line" (await-line service) (format nil "busy~%"))

    (dolist (process (list-processes-below *work-folder* :except (service-id service)))
      (sb-posix:kill process sb-posix:sigsegv))

    (let ((end (await-event service "ended")))
      (check-same "the end" (read-field end "reason") "signal")
      (check-same "the signal" (read-field end "signal") sb-posix:sigsegv))

    (check-same "the state" (read-field (await-event service "state") "state") "faulted")))

(defun test-a-program-has-the-usual-stack ()
  (with-service (service)
    (start-project service "hang")
    (check-same "the first line" (await-line service) (format nil "busy~%"))

    (let ((processes (list-processes-below *work-folder* :except (service-id service))))
      (check-same "the stack of a program"
                  (remove-duplicates (mapcar #'read-stack-limit processes) :test #'equal)
                  (list "8388608")))

    (ask service "stop")
    (await-event service "ended")))

(defun test-one-long-line ()
  (with-service (service)
    (start-project service "one_line")
    (check-that "a line of 200,000 letters comes whole"
                (string= (await-line service)
                         (format nil "~Aend~%"
                                 (join-texts (loop repeat 20000 collect "1234567890")))))))

(defun test-bytes ()
  (with-service (service)
    (start-project service "bytes")

    (let* ((end (format nil "€~%"))
           (text (loop for sofar = (await-text service)
                         then (join-texts (list sofar (await-text service)))
                       until (contains end sofar)
                       finally (return sofar))))
      (check-same "bytes that are no text"
                  text
                  (format nil "a~C~Cé\"\\~%~A" (code-char #xFFFD) (code-char 0) end)))))

(defun test-other-targets ()
  (dolist (board '("LinuxThumb" "LinuxRISCV64"))
    (with-service (service)
      (start-project service "fault" "board" board)
      (check-same board (read-field (await-event service "fault") "code") "V0504")
      (check-same board (read-field (await-event service "ended") "reason") "fault"))))

(defun test-a-target-with-fewer-floats ()
  "A program with f64 goes to LinuxThumb in place of LinuxX86_64."
  (with-service (service)
    (start-project service "decimal" "board" "LinuxThumb")
    (keep-until service "ended")
    (check-same "what it calculates"
                (collect-text service "output")
                (format nil "~{small ~D~%~}" (list 0 0 0 1)))
    (check-same "the end" (read-field (await-event service "ended") "code") 0)))

(defun test-order-of-output-and-log ()
  (with-service (service)
    (start-project service "order")
    (keep-until service "output"
                :wanted (lambda (given) (contains "a name, if" (read-field given "text"))))
    (ask service "input" "text" (format nil "Ada~%"))

    (let* ((fault (keep-until service "fault"))
           (given (list-given service "output"))
           (texts (join-texts (read-fields given "text"))))
      (check-same "the rule that broke" (read-field fault "code") "V0504")
      (check-that "the text begins in order"
                  (starts-with (format nil "first~%second~%third~%a name, iffault[fault[V0504]: ")
                               texts))
      (check-same "the stream of the fault"
                  (read-field (find "fault[V0504]: " given
                                    :key (lambda (event) (read-field event "text"))
                                    :test #'starts-with)
                              "stream")
                  "log"))))
