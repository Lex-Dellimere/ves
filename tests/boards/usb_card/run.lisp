;;;; Uses the network card of a simulated Pico 2 as a laptop does, and pulls its cable. The same
;;;; card on a Pico 1 stands beside a busy device at an old hub.

;; It needs busybox, ip, ping and unshare for the laptop.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(defpackage :usb-card
  (:use :cl :ves-base :ves-tests))

(in-package :usb-card)

(defconstant +patience+ 200 "The seconds that a part may take.")

(defparameter *pings* (call-simulator "send_pings.lisp"))
(defparameter *laptop* (join-path (this-folder) "laptop.lisp"))

(defparameter *parts*
  (list (list "full" *pings* '("--count" "60" "--size" "1472"))
        (list "pull" *pings* '("--seed" "2" "--trouble" "pull"))
        (list "pause" *pings* '("--seed" "3" "--trouble" "pause"))
        (list "laptop" (list "unshare" "-rn" "sbcl" "--script" *laptop*) '())
        (list "pico" *pings* '("--count" "60" "--pico"))
        (list "pico_pull" *pings* '("--seed" "2" "--trouble" "pull" "--pico")))
  "The name of each part, its program, and the options that stand behind the board's program.")

(defparameter *pico-words*
  '(("board = Pico2" "board = Pico")
    ("size = 4MiB" "size = 2MiB")
    ("size = 520KiB" "size = 256KiB"))
  "What the build.ves of the example says for a Pico 1.")

(defun is-for-pico (part)
  (starts-with "pico" (first part)))

(defun move-to-pico (folder)
  (let ((path (join-path folder "build.ves")))
    (loop for (old new) in *pico-words*
          do (replace-in-file path old new))))

(defun build-card (folder &key moves)
  "Builds the example in the folder and gives its program."
  (copy-folder (project-path "examples/net/usb_network_card") folder :except '("build"))

  (when moves
    (move-to-pico folder))

  (let ((outcome (run-program (list (find-compiler) "build" folder) :seconds +patience+)))
    (unless (has-succeeded outcome)
      (error "the card does not build: ~A" (outcome-errors outcome)))

    (join-path folder "build/program")))

(defun list-checks (outcome)
  "Gives the lines of a part that say what holds."
  (remove-if-not (lambda (line) (or (starts-with "ok" line) (starts-with "FAIL" line)))
                 (split-lines (outcome-output outcome))))

(defun check-part (part board)
  "Gives nil, or what is wrong."
  (destructuring-bind (name words options) part
    (let ((outcome (run-program (append words (list board) options)
                                :join-errors t
                                :seconds +patience+)))
      (dolist (line (list-checks outcome))
        (print-line "~A: ~A" name (cut-text line 160)))

      (unless (has-succeeded outcome)
        (format nil "ended with ~A: ~A" (outcome-code outcome) (outcome-output outcome))))))

(defun choose-parts (names)
  (if names
      (loop for name in names
            collect (or (assoc name *parts* :test #'string=)
                        (error "there is no part ~A" name)))
      *parts*))

(defun main (&key jobs words)
  (with-work-folder (folder)
    (let ((parts (choose-parts words))
          (board (build-card (join-path folder "pico2")))
          (small-board (build-card (join-path folder "pico") :moves t)))
      (prepare-simulator)
      (report-tally (check-all (lambda (part)
                                 (check-part part (if (is-for-pico part) small-board board)))
                               parts
                               :jobs jobs
                               :name #'first)
                    "parts of the USB network card pass"))))

(run-driver #'main
            :about "Uses the network card of a simulated Pico 2 as a laptop does."
            :words "full, pull, pause, laptop, pico or pico_pull, or none for all"
            :options '(("--jobs N" :whole 2 "how many parts run at a time")))
