;;;; Lets a debugger hold a program on the simulated Pico or Pico 2, through GDB's remote protocol.
;;;;
;;;; ves trace and ves replay use four commands more: trace keeps what happens, outside LINE gives
;;;; one input and outside alone forgets those of the file, until SECONDS stops the chip at a time
;;;; with T85, and more gives the next part of the trace.

(defpackage :debug-server
  (:use :cl :words :octets :core-state :core-run :single-floats :chip-state :watchdog :uf2-image
        :usb-host :pico2 :rp2040 :options :board-inputs :trace-recorder :packet-line)
  (:export #:serve-debugger))

(in-package :debug-server)

(defconstant +at-once+ 20000 "The instructions between two looks at the line.")
(defconstant +part-size+ 4000)

(defstruct tracing
  "Text is the rest of the trace that the debugger has not read, or NIL before it asks."
  (recorder (make-recorder) :type recorder)
  (text nil :type (or null string)))

(defstruct server
  "Traps holds the addresses at which the program is held. Told counts the bytes of the log that
were printed. Reason says why the chip stopped."
  (line nil :type packet-line)
  (chip nil :type chip)
  (output nil :type stream)
  (traps (make-hash-table) :type hash-table)
  (inputs '() :type list)
  (has-begun nil :type boolean)
  (tracing nil :type (or null tracing))
  (told 0 :type fixnum)
  (reason "" :type string))

(defun answer (server text)
  (send-packet (server-line server) text))

(defun find-core (server)
  (chip-core (server-chip server)))

;;; The log

(defun show-log (server)
  "Prints what the board has logged since the last time, and sends it to a debugger that traces."
  (let* ((received (host-received (find-host (server-chip server))))
         (part (subseq received (server-told server))))
    (setf (server-told server) (length received))
    (write-string (decode-text part) (server-output server))
    (finish-output (server-output server))

    (when (and (plusp (length part)) (server-tracing server))
      (answer server (concatenate 'string "O" (encode-hex part))))))

;;; Runs

(defun hold-chip (server chip)
  "Takes a chip whose core stops at the traps of the debugger."
  (setf (server-chip server) chip)
  (setf (core-traps (chip-core chip)) (server-traps server)))

(defun begin-run (server)
  "Gives the chip its inputs before its first instruction."
  (setf (server-has-begun server) t)
  (give-inputs (server-chip server) (server-inputs server))

  (when (server-tracing server)
    (follow-chip (tracing-recorder (server-tracing server)) (server-chip server))))

(defun list-later-octets (inputs now)
  "The bytes for the serial ports that a new chip does not know of."
  (remove-if-not (lambda (input)
                   (and (string= (input-name input) "receive")
                        (not (eq (input-target input) :usb))
                        (> (input-seconds input) now)))
                 inputs))

(defun restart-chip (server reason)
  "Goes on with the chip after a reset."
  (let ((recorder (tracing-recorder (server-tracing server)))
        (now (read-seconds (server-chip server))))
    (note-words recorder "restart \"~A\"" reason)
    (hold-chip server (start-again (server-chip server) reason))
    (follow-chip recorder (server-chip server))
    (give-inputs (server-chip server) (list-later-octets (server-inputs server) now))))

(defun is-at-end (chip)
  (let ((end (world-end (chip-world chip))))
    (and end
         (>= (read-seconds chip) end))))

(defun stand-at-end (server)
  "Holds the chip at the time of until, from where it may go on."
  (setf (world-end (chip-world (server-chip server))) nil)
  (ask-for-event (find-core server) 0)
  "T85")

(defun goes-on-after (server reason)
  "A trace goes on over a restart, but for the one into the USB loader."
  (and (server-tracing server)
       (is-reset reason)
       (string/= reason +loader-reset+)))

(defun end-run (server reason)
  "What the debugger hears of a chip that has stopped, or NIL when it runs on."
  (show-log server)

  (cond ((is-at-end (server-chip server)) (stand-at-end server))
        ((goes-on-after server reason) (restart-chip server reason) nil)
        (t
         (format (server-output server) "~A~%" reason)
         (finish-output (server-output server))
         (setf (server-reason server) reason)
         "W00")))

(defun run-part (server)
  "Runs some instructions. Gives what the debugger hears, or NIL when the program runs on."
  (handler-case (run-core (find-core server) +at-once+)
    (run-stopped (stop)
      (end-run server (stop-reason stop)))
    (:no-error (result)
      (cond ((eq result :held) "T05")
            (t
             (show-log server)
             (and (take-interrupt (server-line server))
                  "T02"))))))

(defun run-program (server)
  (unless (server-has-begun server)
    (begin-run server))

  (loop thereis (run-part server)))

;;; Memory and registers

(defun write-little-hex (word)
  (encode-hex (loop for index from 0 below 4
                    collect (ldb (byte 8 (* 8 index)) word))))

(defun describe-registers (core)
  (format nil "~{~A~}"
          (mapcar #'write-little-hex
                  (append (coerce (core-registers core) 'list)
                          (list (read-flags core))))))

(defun read-chip-memory (core address size)
  "The bytes of a range, read word by word."
  (let ((first (logandc2 address 3))
        (output (make-output)))
    (loop for place from first below (+ address size) by 4
          for word = (read-memory core place 4)
          do (dotimes (index 4)
               (append-octet output (ldb (byte 8 (* 8 index)) word))))

    (subseq output (- address first) (+ (- address first) size))))

(defun split-at (text letter)
  (let ((place (position letter text)))
    (values (subseq text 0 place)
            (if place (subseq text (1+ place)) ""))))

(defun read-range (text)
  "An address and a size in hexadecimal digits with a comma between them."
  (multiple-value-bind (address size) (split-at text #\,)
    (values (parse-integer address :radix 16)
            (parse-integer size :radix 16))))

(defun show-memory (server words)
  (multiple-value-bind (address size) (read-range words)
    (handler-case (encode-hex (read-chip-memory (find-core server) address size))
      ((or core-fault run-stopped) ()
        "E01"))))

(defun change-memory (server words)
  (multiple-value-bind (range digits) (split-at words #\:)
    (let ((address (read-range range))
          (core (find-core server)))
      (handler-case (loop for octet across (decode-hex-digits digits)
                          for place from address
                          do (write-memory core place 1 octet)
                          finally (return "OK"))
        ((or core-fault run-stopped) ()
          "E01")))))

(defun change-trap (server is-set words)
  (let ((address (read-range words)))
    (if is-set
        (setf (gethash address (server-traps server)) t)
        (remhash address (server-traps server)))

    "OK"))

(defun step-once (server)
  (with-plain-floats
    (step-core (find-core server)))

  "T05")

;;; The commands that the protocol of GDB does not have

(defun give-part (server)
  "The next part of the trace in hexadecimal digits, and OK behind the last one."
  (let* ((tracing (server-tracing server))
         (text (or (tracing-text tracing)
                   (write-trace (tracing-recorder tracing)
                                (server-inputs server)
                                (server-reason server))))
         (end (min +part-size+ (length text))))
    (setf (tracing-text tracing) (subseq text end))

    (if (zerop end)
        "OK"
        (encode-hex (sb-ext:string-to-octets (subseq text 0 end) :external-format :utf-8)))))

(defun take-input-line (server words)
  (let ((input (read-input words)))
    (cond (input
           (add-item (server-inputs server) input)
           "OK")
          (t "E01"))))

(defun obey (server command)
  "Answers a command. An empty answer says that it is not known, and E01 that its words are wrong."
  (multiple-value-bind (name words) (split-at command #\Space)
    (cond ((string= name "trace") (setf (server-tracing server) (make-tracing)) "OK")
          ((string= command "outside") (setf (server-inputs server) '()) "OK")
          ((string= name "outside") (take-input-line server words))
          ((string= name "until")
           (setf (world-end (chip-world (server-chip server))) (read-number words))
           "OK")
          ((and (string= name "more") (server-tracing server) (server-has-begun server))
           (give-part server))
          (t ""))))

;;; The conversation

(defun begins-with (text start)
  (and (>= (length text) (length start))
       (string= start text :end2 (length start))))

(defun stop-acknowledging (server)
  (answer server "OK")
  (setf (is-line-acknowledging (server-line server)) nil))

(defun answer-packet (server body)
  "Answers a packet. Gives whether the debugger has more to say."
  (let ((rest (if (string= body "") "" (subseq body 1))))
    (flet ((tell (text)
             (answer server text)
             t))
      (cond ((string= body "QStartNoAckMode") (stop-acknowledging server) t)
            ((begins-with body "?") (tell "T05"))
            ((begins-with body "g") (tell (describe-registers (find-core server))))
            ((begins-with body "m") (tell (show-memory server rest)))
            ((begins-with body "M") (tell (change-memory server rest)))
            ((begins-with body "Z0,") (tell (change-trap server t (subseq body 3))))
            ((begins-with body "z0,") (tell (change-trap server nil (subseq body 3))))
            ((begins-with body "s") (tell (step-once server)))
            ((begins-with body "c")
             (let ((told (run-program server)))
               (answer server told)
               (or (string/= told "W00")
                   (server-tracing server))))
            ((begins-with body "D") (answer server "OK") nil)
            ((begins-with body "qRcmd,")
             (tell (obey server (decode-text (decode-hex-digits (subseq body 6))))))
            (t (tell ""))))))

(defun prepare-chip (program)
  (let* ((path (concatenate 'string program ".uf2"))
         (chip (make-chip-for path)))
    (setf (world-end (chip-world chip)) nil)
    (load-uf2 chip path)
    (start-program chip)
    chip))

(defun serve-debugger (words output)
  "PROGRAM PLACE [FILE]: waits at a place for one debugger, and reads PROGRAM.uf2 when it comes."
  (destructuring-bind (&optional program place inputs) words
    (unless place
      (error 'usage-error :text "gdb_server.lisp PROGRAM PLACE [FILE]"))

    (handler-case
        (let* ((given (and inputs (read-inputs inputs)))
               (line (open-packet-line place (lambda (where)
                                               (format output "ready ~A~%" where)
                                               (finish-output output))))
               (chip (prepare-chip program))
               (server (make-server :line line :chip chip :output output :inputs given)))
          (hold-chip server chip)
          (loop while (answer-packet server (read-packet line))))
      (line-ended ()
        nil)))

  0)
