;;;; Joins a program on this computer to a program on the simulated Pico 2, over its USB cable.

(defpackage :cable-run
  (:use :cl :words :octets :core-state :core-run :chip-state :stories :usb-controller :usb-host
        :uf2-image :pico2 :options :descriptors :pace)
  (:export #:run-cable))

(in-package :cable-run)

(defparameter *usage*
  "join_pico2.lisp PROGRAM HOST_PROGRAM [--milliseconds N] [--pin N] [--switches N]

PROGRAM is build/program of a project for the board Pico2, and PROGRAM.uf2 lies beside it.
HOST_PROGRAM reads the port from standard input and writes to it on standard output, as after
stty raw -echo min 0 time 0. It starts when the board has shown itself, and the run ends with it or
at the time given on the board. The simulation never runs ahead of the clock of this computer, and
it may fall behind, so both programs have to bear a slow answer. --switches fails the run unless the
pin has changed so often since the port opened.")

(defconstant +endpoint+ 2)
(defconstant +packet-size+ 64)
(defconstant +packet-pause+ 60d-6)
(defconstant +idle-pause+ 500d-6)
(defconstant +most+ 4096)

(defstruct desk
  "The program on this computer. Near is the end of the line that the simulation holds, and waiting
what the program sent that the board has not taken yet."
  (host nil :type host)
  (command "" :type string)
  (process nil)
  (near 0 :type fixnum)
  (opened-at 0d0 :type double-float)
  (pace nil :type (or null pace))
  (is-input-odd nil :type boolean)
  (is-output-odd nil :type boolean)
  (waiting (make-octets 0) :type octets))

(defun start-process (desk)
  (multiple-value-bind (near far) (open-raw-line)
    (let ((line (sb-sys:make-fd-stream far :input t :output t :element-type :default)))
      (setf (desk-near desk) near)
      (setf (desk-process desk)
            (sb-ext:run-program (desk-command desk) '()
                                :input line :output line :error :stream :wait nil)))))

(defun open-desk (desk)
  (start-process desk)

  (let ((now (read-host-time (desk-host desk))))
    (setf (desk-opened-at desk) now)
    (setf (desk-pace desk) (begin-pace now))))

(defun is-running (desk)
  (eq (sb-ext:process-status (desk-process desk)) :running))

;;; The bytes between the program and the board

(defun pass-to-desk (desk)
  "Hands a packet of the board to the program. Gives whether there was one."
  (let ((packet (take-packet (host-chip (desk-host desk)) +endpoint+ (desk-is-input-odd desk))))
    (when (eq packet :refused)
      (stop-run "the board refuses to send"))

    (when packet
      (setf (desk-is-input-odd desk) (not (desk-is-input-odd desk)))
      (write-fully (desk-near desk) packet)
      t)))

(defun collect-waiting (desk)
  (let ((data (read-waiting (desk-near desk) +most+)))
    (when data
      (setf (desk-waiting desk) (concatenate 'octets (desk-waiting desk) data)))))

(defun pass-to-board (desk)
  (collect-waiting desk)

  (let* ((waiting (desk-waiting desk))
         (count (min +packet-size+ (length waiting)))
         (is-odd (desk-is-output-odd desk))
         (chip (host-chip (desk-host desk))))
    (when (and (plusp count)
               (eq (give-packet chip +endpoint+ is-odd (subseq waiting 0 count)) :taken))
      (setf (desk-is-output-odd desk) (not is-odd))
      (setf (desk-waiting desk) (subseq waiting count)))))

(defun pass-bytes-until-end (desk)
  (unless (is-running desk)
    (stop-run "the program on the computer has ended"))

  (let ((has-packet (pass-to-desk desk))
        (host (desk-host desk)))
    (pass-to-board desk)
    (keep-pace (desk-pace desk) (read-host-time host))
    (pause host
           (if (or has-packet (plusp (length (desk-waiting desk))))
               +packet-pause+
               +idle-pause+)
           (lambda (time)
             (declare (ignore time))
             (pass-bytes-until-end desk)))))

(defun use-desk (desk)
  (in-turn
    (:then nil (open-port (desk-host desk)))
    (open-desk desk)
    (pass-bytes-until-end desk)))

(defun connect-desk (chip command)
  (let* ((host (make-host :chip chip))
         (desk (make-desk :host host :command command)))
    (setf (host-use-port host) (lambda (host)
                                 (declare (ignore host))
                                 (use-desk desk)))
    (connect-host chip host)
    desk))

;;; The run and what it tells

(defun run-until-stop (chip)
  "Gives why the chip stopped."
  (handler-case (run-core (chip-core chip) +never+)
    (run-stopped (stop)
      (stop-reason stop))))

(defun end-process (desk)
  "Gives the exit code of the program, or NIL when it had to be ended here."
  (let ((process (desk-process desk)))
    (if (is-running desk)
        (progn
          (sb-ext:process-kill process sb-posix:sigkill)
          (sb-ext:process-wait process)
          nil)
        (sb-ext:process-exit-code process))))

(defun count-switches (chip pin start)
  (loop for (seconds changed-pin) across (history-pin-changes (chip-history chip))
        count (and (= changed-pin pin) (>= seconds start))))

(defun print-errors (desk stream)
  (loop with errors = (sb-ext:process-error (desk-process desk))
        for line = (read-line errors nil)
        while line
        do (write-line line stream)))

(defun judge-run (desk chip reason options stream)
  "Prints how the run went and gives the exit code."
  (let* ((pin (find-option options "--pin" 25))
         (wanted (find-option options "--switches"))
         (code (end-process desk))
         (switches (count-switches chip pin (desk-opened-at desk))))
    (print-errors desk stream)
    (format stream "pin ~D changed ~D times~%" pin switches)
    (format stream "~A~@[ with ~D~]~%" reason code)

    (if (and (eql code 0)
             (or (null wanted) (= wanted switches)))
        0
        1)))

(defun read-milliseconds (text)
  (/ (read-number text) 1000))

(defparameter *options*
  '(("--milliseconds" . read-milliseconds)
    ("--pin" . read-integer)
    ("--switches" . read-integer)))

(defun run-cable (words stream)
  (multiple-value-bind (options programs) (read-options words *options*)
    (unless (= (length programs) 2)
      (error 'usage-error :text *usage*))

    (destructuring-bind (program host-program) programs
      (let* ((chip (make-pico2))
             (desk (connect-desk chip (sb-ext:native-namestring (truename host-program)))))
        (setf (world-end (chip-world chip)) (find-option options "--milliseconds" 10d0))
        (load-uf2 chip (concatenate 'string program ".uf2"))
        (start-program chip)

        (let ((reason (run-until-stop chip)))
          (cond ((desk-process desk) (judge-run desk chip reason options stream))
                (t
                 (format stream "~A, and the board never showed a port~%" reason)
                 1)))))))
