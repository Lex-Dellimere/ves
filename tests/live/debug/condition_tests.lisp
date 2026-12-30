;;;; Stops with a condition or a count, in ves debug and in ves live.

(defpackage :condition-tests
  (:use :cl :ves-base :ves-base/patterns :checks :dialog :live-debugger :made-projects :service))

(in-package :condition-tests)

(defparameter *stop-part* "car.trim = car.trim | " "It stands on the line where all stops are.")

(defparameter *conditions*
  '(("when rung == 16" 16)
    ("when is_late" 31)
    ("when car.trim >= 34 and car.mode == Ringing" 40)
    ("when half == 25 or rung == 45" 45)
    ("when car.speed > 30.0" 61)
    ("when not rung < 70" 70)
    ("when rung != 71" 72)
    ("after 20" 93)
    ("when car.mode == Off after 3" 97))
  "Each with the turn at which the program then stands.")

(defun find-stop-line (text)
  (1+ (find-line text *stop-part*)))

(defun stand-with (dialog line condition)
  "Sets the only stop, goes on and gives the turn at which the program stands."
  (check-says dialog
              (format nil "stop ~D ~A" line condition)
              (format nil "Holds at src/main.ves:~D ~A" line condition))

  (let ((told (check-says dialog "go" (format nil "src/main.ves:~D in Main" line))))
    (check-lacks told "can't be told"))

  (parse-integer (second (find-match "rung: u32 = (\\d+)" (say dialog "show rung")))))

(defun check-conditions (dialog text)
  (loop for (condition turn) in *conditions*
        do (check-same condition (stand-with dialog (find-stop-line text) condition) turn))

  (check-says dialog "stops" "when car.mode == Off after 3, met 4 times"))

(defun test-dialog-holds-when-it-should ()
  (let ((text (read-source "choosing")))
    (with-dialog (dialog "choosing" text)
      (check-conditions dialog text))))

(defun pico-test-holds-when-it-should (board)
  (let ((text (read-source "choosing")))
    (with-pico-dialog (dialog "choosing" text board)
      (check-conditions dialog text))))

(defun board-test-board-holds-when-it-should (board)
  (let ((text (read-source "choosing")))
    (with-dialog (dialog "choosing" text :board board)
      (check-conditions dialog text))))

;;; Conditions that make no sense

(defparameter *unreadable*
  '(("when rung = 3" "compares with")
    ("when rung ==" "right side")
    ("after x" "needs a number")
    ("when rung == 3 and half == 2 or is_late" "with one of them"))
  "No stop is set for these.")

(defparameter *unanswerable*
  '(("when nobody == 3" "nobody: no such name")
    ("when rung == nobody" "nobody: no such name")
    ("when car == 3" "only a number")
    ("when rung == 70000000000" "u32 holds")
    ("when rung" "has to be a bool"))
  "The program stands at these and says what is wrong.")

(defun test-dialog-tells-a-condition-it-cannot-ask ()
  (let* ((text (read-source "choosing"))
         (line (find-stop-line text)))
    (with-dialog (dialog "unasked" text)
      (loop for (condition words) in *unreadable*
            do (check-lacks (check-says dialog (format nil "stop ~D ~A" line condition) words)
                            "Holds at"))

      (check-says dialog "stops" "There are no stop lines.")

      (loop for (condition words) in *unanswerable*
            do (check-says dialog (format nil "stop ~D ~A" line condition) "Holds at")
               (check-says dialog "go" "can't be told" words)))))

;;; In ves live

(defun check-turn (service turn)
  (await-pause service "line")
  (check-same "the turn"
              (read-field (read-value service "rung" "frame" 0) "text")
              (princ-to-string turn)))

(defun go-to-stop (service line &rest names-and-values)
  (set-stops service (apply #'make-stop-line line names-and-values))
  (ask service "continue"))

(defun test-live-holds-when-it-should ()
  (let* ((text (read-source "choosing"))
         (line (find-line text *stop-part*)))
    (with-service (service)
      (build-kept service "choosing" text)

      (let ((told (aref (set-stops service (make-stop-line line "when" "rung == 16")) 0)))
        (check-same "that it is set" (read-field told "set") t)
        (check-same "its condition" (read-field told "when") "rung == 16")
        (check-that "nothing is wrong with it" (not (ves-base/json:find-json told "problem"))))

      (ask service "run")
      (check-turn service 16)
      (go-to-stop service line "when" "car.mode == Ringing")
      (check-turn service 40)
      (go-to-stop service line "when" "rung > 40" "after" 9)
      (check-turn service 50)

      (let ((told (aref (set-stops service (make-stop-line line "when" "rung = 3")) 0)))
        (check-same "a condition that nobody can read" (read-field told "set") nil)
        (check-parts (read-field told "problem") "compares with")))))
