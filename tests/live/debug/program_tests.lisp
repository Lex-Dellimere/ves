;;;; What ves live can do with a program that keeps its values, and what it tells of the program.

(defpackage :program-tests
  (:use :cl :ves-base :ves-base/json :checks :live-debugger :made-projects :projects :service))

(in-package :program-tests)

(defparameter *debugging* '("pause" "continue" "step" "stops" "frames" "read"
                              "registers" "memory"))

(defun list-abilities (service)
  (coerce (read-field (ask service "hello") "abilities") 'list))

(defun has-ability (service name)
  (member name (list-abilities service) :test #'string=))

(defun test-live-lists-what-it-can ()
  (with-service (service)
    (let ((folder (make-project "abilities" (read-source "timer"))))
      (check-that "no steps without a build" (not (has-ability service "step")))
      (ask service "build" "path" folder)
      (check-that "no steps in a plain build" (not (has-ability service "step")))

      (ask service "build" "path" folder "keeps_values" t)
      (check-same "what is missing"
                  (set-difference *debugging* (list-abilities service) :test #'string=)
                  '()))

    (dolist (method '("pause" "continue" "step" "frames" "read"))
      (check-same method (refusal-code service method) 4))))

(defun test-live-ends-the-input ()
  (with-service (service)
    (start-project service "echo")
    (ask service "input" "text" (format nil "Ada~%") "ends" t)

    (let ((end (await-event service "ended")))
      (check-same "the end" (read-field end "reason") "exit")
      (check-same "its code" (read-field end "code") 4))))

;;; The clock and the figures

(defun test-live-tells-the-clock-of-the-program ()
  (let ((text (read-source "clock" "Target" "Linux")))
    (with-service (service)
      (build-kept service "clock" text)
      (set-stops service (find-line text "now = "))
      (ask service "run")

      (let ((first (await-pause service "line")))
        (check-that "the time since the start is not more than the clock"
                    (<= (or (find-json first "since") 0) (read-field first "clock")))
        (sleep 0.6)
        (ask service "continue")

        (let* ((second (await-pause service "line"))
               (since (read-field second "since")))
          (check-that (format nil "the pause does not count: ~D ns" since)
                      (< 50000000 since 550000000))
          (check-that "both clocks fit"
                      (<= since
                          (+ 1000 (- (read-field second "clock")
                                     (read-field first "clock"))))))))))

(defun check-figures (one two)
  (let ((first-time (read-field one "time"))
        (time (read-field two "time")))
    (check-that "they come within a second" (< 0 (- time first-time) 1000000))
    (check-that "the time of the processor goes on, and is less than the time"
                (and (< 0 (read-field one "processor") time)
                     (<= (read-field one "processor") (read-field two "processor"))
                     (< (read-field two "processor") time)))
    (check-that "the memory of a small program" (<= 4096 (read-field two "memory") 99999999))))

(defun test-live-tells-figures ()
  (with-service (service)
    (ask service "build" "path" (make-project "figures" (read-source "timer" "60 ->" "6000 ->")))
    (ask service "run")
    (check-that "it can tell figures" (has-ability service "figures"))
    (ask service "figures" "rate" 20)

    (let* ((one (await-event service "figures"))
           (two (await-event service "figures")))
      (check-figures one two))

    (ask service "figures" "rate" 0)
    (clear-events service)
    (sleep 0.2)
    (ask service "hello")
    (check-same "figures after that" (list-given service "figures") '())))

;;; Other processors

(defparameter *runners*
  '(("LinuxRISCV32" "qemu-riscv32")
    ("LinuxRISCV64" "qemu-riscv64")
    ("LinuxArm64" "qemu-aarch64")
    ("LinuxThumb" "qemu-arm")))

(defun retarget (folder target)
  (let ((path (join-path folder "build.ves")))
    (write-text path (replace-once (read-text path) "LinuxX86_64" target))))

(defun test-live-keeps-parameters-apart ()
  "The rule of the first parameter opens blocks before the second one is taken."
  (loop for (target runner) in *runners*
        do (let ((folder (make-project (format nil "ruled_~A" target) (read-source "ruled"))))
             (retarget folder target)

             (with-service (service)
               (check-that target
                           (read-field (ask service "build" "path" folder "keeps_values" t)
                                       "succeeded")))

             (check-parts (outcome-output (run-program (list runner (find-program-file folder))
                                                       :join-errors t
                                                       :seconds 20))
                          "5 8 16"))))
