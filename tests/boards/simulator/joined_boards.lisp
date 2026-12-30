;;;; Two simulated Pico 2 boards whose first serial ports are joined by a line that can damage
;;;; bytes.

(defpackage :joined-boards
  (:use :cl :words :octets :noise :core-state :core-run :chip-state :serial-port :usb-host
        :uf2-image :pico2 :options)
  (:export #:run-joined))

(in-package :joined-boards)

(defparameter *usage*
  "joined_pico2.lisp ONE TWO [--milliseconds N] [--damage N] [--drop N] [--seed N] [--start MS]
                   [--until TEXT]

ONE and TWO are build/program of a project each, with program.uf2 beside it. Each byte reaches the
other board when its last bit has gone out. Of N bytes about one is damaged or lost on the way. The
second board gets power MS milliseconds after the first. The run ends early once both have logged
TEXT. What each board logs over USB is printed.")

(defconstant +slice+ 80d-6 "A byte takes longer than this, so each board knows of it in time.")

(defstruct board
  "Start is when the board gets power. Reason says why it stopped, or is NIL while it runs."
  (name "" :type string)
  (chip nil :type chip)
  (start 0d0 :type double-float)
  (reason nil :type (or null string)))

(defstruct joint
  "Carries bytes from one board to another. Of damage and of drop bytes about one is damaged or
lost, and 0 says none."
  (sender nil :type board)
  (taker nil :type board)
  (dice nil :type noise)
  (damage 0 :type (unsigned-byte 32))
  (drop 0 :type (unsigned-byte 32))
  (carried 0 :type fixnum)
  (damaged 0 :type fixnum)
  (dropped 0 :type fixnum))

(defun find-port (board)
  (find-serial (board-chip board) :uart0))

(defun happens (joint chances)
  "Whether something happens that does so once in so many times."
  (and (plusp chances)
       (zerop (next-below (joint-dice joint) chances))))

(defun damage-octet (joint octet)
  "The byte with one bit flipped, and sometimes without its stop bit."
  (incf (joint-damaged joint))

  (let ((place (next-below (joint-dice joint) 8)))
    (values (logxor octet (ash 1 place))
            (if (happens joint 4) +framing+ 0))))

(defun deliver (joint octet end errors)
  (let* ((taker (joint-taker joint))
         (at (- (+ end (board-start (joint-sender joint))) (board-start taker))))
    (when (and (>= at 0) (is-receiving (board-chip taker) :uart0))
      (give-octets (board-chip taker) :uart0 (vector octet) at errors))))

(defun carry (joint octet end)
  (incf (joint-carried joint))

  (cond ((happens joint (joint-drop joint)) (incf (joint-dropped joint)))
        ((happens joint (joint-damage joint))
         (multiple-value-bind (damaged errors) (damage-octet joint octet)
           (deliver joint damaged end errors)))
        (t (deliver joint octet end 0))))

(defun join-boards (sender taker dice options)
  (let ((joint (make-joint :sender sender
                           :taker taker
                           :dice dice
                           :damage (find-option options "--damage" 0)
                           :drop (find-option options "--drop" 0))))
    (setf (serial-listener (find-port sender))
          (lambda (octet end) (carry joint octet end)))
    joint))

;;; Runs

(defun start-board (program name start)
  (let ((chip (make-pico2)))
    (load-uf2 chip (concatenate 'string program ".uf2"))
    (start-program chip)
    (setf (serial-may-lose (find-serial chip :uart0)) t)
    (make-board :name name :chip chip :start start)))

(defun run-until (board seconds)
  "Runs a board up to a time of the first one."
  (unless (or (board-reason board) (<= seconds (board-start board)))
    (setf (board-reason board)
          (run-to (board-chip board) (- seconds (board-start board))))))

(defun has-logged (board text)
  (search (sb-ext:string-to-octets text) (host-received (find-host (board-chip board)))))

(defun run-both (boards end wanted)
  "Runs both boards side by side, and gives the time at which the run ended."
  (loop with now = 0d0
        while (and (< now end) (notany #'board-reason boards))
        do (incf now +slice+)

           (dolist (board boards)
             (run-until board now))
        until (and wanted (every (lambda (board) (has-logged board wanted)) boards))
        finally (return now)))

(defun print-board (board joint now stream)
  (format stream "board ~A: ~A~%"
          (board-name board)
          (or (board-reason board) (format nil "~A ms" (write-fixed (* now 1000) 0))))
  (write-string (decode-text (host-received (find-host (board-chip board)))) stream)
  (format stream "~D bytes sent, ~D damaged and ~D lost on the way, ~D came to a full buffer~%"
          (joint-carried joint)
          (joint-damaged joint)
          (joint-dropped joint)
          (serial-lost (find-port board))))

(defun read-milliseconds (text)
  (/ (read-number text) 1000))

(defparameter *options*
  '(("--milliseconds" . read-milliseconds)
    ("--damage" . read-integer)
    ("--drop" . read-integer)
    ("--seed" . read-integer)
    ("--start" . read-milliseconds)
    ("--until" . identity)))

(defun run-joined (words stream)
  (multiple-value-bind (options programs) (read-options words *options*)
    (unless (= (length programs) 2)
      (error 'usage-error :text *usage*))

    (let* ((one (start-board (first programs) "one" 0d0))
           (two (start-board (second programs) "two" (find-option options "--start" 0d0)))
           (dice (start-noise (find-option options "--seed" 1)))
           (joints (list (join-boards one two dice options) (join-boards two one dice options)))
           (now (run-both (list one two)
                          (find-option options "--milliseconds" 1d0)
                          (find-option options "--until"))))
      (loop for board in (list one two)
            for joint in joints
            do (print-board board joint now stream))))

  0)
