;;;; Uses the network card of a simulated Pico 2 as a laptop does. Start it with unshare -rn.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-parts "web_page")

(defpackage :laptop
  (:use :cl :ves-base :ves-tests :web-page))

(in-package :laptop)

(defparameter *board* "10.7.0.1")
(defparameter *ping-sizes* '(0 1 5 6 7 21 22 23 24 85 86 87 500 1472))

(defparameter *refused*
  '(("/off" "GET") ("/off" "HEAD") ("/off" "DELETE") ("/" "DELETE") ("/" "POST")))

(defparameter *lease-script*
  "#!/bin/sh
echo \"$1 $ip $subnet $router $dns $lease $serverid\" >> ~A/told
"
  "What busybox runs when the board has given it an address.")

(defstruct board
  "The simulated board with its cable, and the lines that it has printed so far."
  program
  (lines '()))

(defun list-board-words (program has-pull)
  (append (call-simulator "join_network.lisp" program "--milliseconds" "60000")
          (and has-pull '("--pull" "1300" "--back" "1700"))))

(defun read-line-in-time (board seconds)
  "Gives nil when the board has ended or says nothing in time."
  (handler-case (read-output-line (board-program board) :seconds seconds)
    (error () nil)))

(defun has-printed (board words)
  (some (lambda (line) (contains words line)) (board-lines board)))

(defun wait-for (board words &optional (seconds 80))
  "Tells whether a line with these words has come, or comes in time."
  (let ((end (+ (get-universal-time) seconds)))
    (loop until (has-printed board words)
          do (let* ((left (- end (get-universal-time)))
                    (line (and (plusp left) (read-line-in-time board left))))
               (unless line
                 (return nil))

               (push line (board-lines board)))
          finally (return t))))

(defun is-running (board)
  "The output of a board that has ended is over."
  (and (read-output-piece (board-program board) :seconds 1) t))

(defun judge (tally words holds &optional detail)
  (if holds
      (count-good tally words)
      (count-bad tally (format nil "~A~@[: ~S~]" words detail))))

(defun run-quietly (&rest words)
  (outcome-output (run-program words :seconds 60)))

(defun ask-for-address (folder)
  "Lets busybox ask for an address, and gives the lines that the board made it write."
  (let ((script (join-path folder "tell")))
    (write-text script (format nil *lease-script* folder))
    (run-quietly "chmod" "755" script)
    (run-quietly "ip" "link" "set" "lo" "up")
    (run-quietly "busybox" "udhcpc" "-i" "usb0" "-f" "-n" "-q" "-t" "9" "-T" "3" "-s" script)

    (split-lines (read-text (join-path folder "told")))))

(defun check-address (tally)
  (let ((told (with-work-folder (folder)
                (ask-for-address folder)))
        (wanted (format nil "bound 10.7.0.2 255.255.255.0   3600 ~A" *board*)))
    (judge tally
           "the laptop gets an address, and keeps its own way out"
           (member wanted told :test #'string=)
           told)
    (run-quietly "ip" "addr" "add" "10.7.0.2/24" "dev" "usb0")))

(defun is-page (path words &optional (method "GET"))
  (let ((answer (ask-page *board* path method)))
    (and (= (answer-status answer) 200) (contains words (answer-body answer)))))

(defun find-status (path &optional (method "GET"))
  (answer-status (ask-page *board* path method)))

(defun check-light (tally)
  "The checks follow each other: the light has to be on while the others are refused."
  (let* ((is-lit (is-page "/on" "Switch it off" "POST"))
         (refused (loop for (path method) in *refused*
                        collect (find-status path method)))
         (is-still-lit (is-page "/" "Switch it off"))
         (is-dark (is-page "/off" "Switch it on" "POST")))
    (judge tally "the button switches the light on and off" (and is-lit is-dark))
    (judge tally
           "and nothing else does"
           (and is-still-lit (every (lambda (status) (= status 405)) refused))
           refused)))

(defun check-pages (tally)
  (judge tally "the page comes" (is-page "/" "Pico 2"))
  (check-light tally)
  (judge tally "a wrong address" (= (find-status "/favicon.ico") 404))

  (let ((statuses (run-jobs #'find-status (make-list 8 :initial-element "/") :jobs 8)))
    (judge tally
           "eight at once"
           (every (lambda (status) (= status 200)) statuses)
           statuses)))

(defun is-ping-answered (size)
  (contains " 0% packet loss"
            (run-quietly "ping" "-c" "1" "-W" "8" "-s" (format nil "~D" size) *board*)))

(defun check-pull (tally board)
  (let ((is-out (wait-for board "the cable is out"))
        (is-back (or (wait-for board "the cable is in at 1.")
                     (wait-for board "the cable is in at 2."))))
    (judge tally "the cable is pulled and put in again" (and is-out is-back))
    (judge tally "the page comes again" (is-page "/" "Pico 2"))))

(defun check-board (tally board has-pull)
  (let ((unanswered (remove-if #'is-ping-answered *ping-sizes*)))
    (judge tally "pings of every kind of size" (null unanswered) unanswered))

  (judge tally
         "the log comes over the same cable"
         (wait-for board "the laptop uses the network card"))

  (when has-pull
    (check-pull tally board))

  (judge tally "the simulation still runs" (is-running board) (first (board-lines board))))

(defun main (&key pull words)
  (with-program (program (list-board-words (first words) pull) :join-errors t)
    (let ((board (make-board :program program))
          (tally (make-tally)))
      (cond ((wait-for board "the cable is in")
             (check-address tally)
             (check-pages tally)
             (check-board tally board pull))
            (t
             (judge tally "a card comes" nil (board-lines board))))

      (report-tally tally "claims about the USB network card hold"))))

(run-driver #'main
            :about "Uses the network card of a simulated Pico 2 as a laptop does."
            :words "PROGRAM, without .uf2"
            :options '(("--pull" :flag nil "pull the cable for 0.4 s")))
