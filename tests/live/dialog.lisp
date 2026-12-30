;;;; Speaks with one ves debug as a person does, and with the server of a simulated Pico.

(defpackage :dialog
  (:use :cl :ves-base :checks :made-projects :parts :processes :sockets)
  (:export #:with-dialog #:with-pico-dialog #:dialog #:dialog-first
           #:find-debugger #:find-target #:interrupt #:send-words #:read-told #:say
           #:set-stop #:check-says #:check-lacks #:list-calls #:end-dialog #:check-end-code
           #:read-server-log #:kill-server #:list-server-words #:prepare-simulator))

(in-package :dialog)

(defparameter *prompt* "> ")
(defconstant +longest-life+ 300)

(defstruct dialog
  "First is what the debugger says before the first command, and rest what came behind a prompt."
  program
  first
  (rest "")
  server
  (log ""))

;;; What it says

(defun find-prompt (text)
  "The place of the first prompt, which stands at the start of a line, or NIL."
  (loop for start = 0 then (1+ place)
        for place = (search *prompt* text :start2 start)
        while place
        when (or (zerop place) (char= (char text (1- place)) #\Newline))
          return place))

(defun take-to-prompt (dialog text)
  "The text before the prompt. What stands behind it is kept."
  (let ((place (find-prompt text)))
    (when place
      (setf (dialog-rest dialog) (subseq text (+ place (length *prompt*))))
      (subseq text 0 place))))

(defun read-told (dialog)
  "What the debugger writes up to its next prompt, or up to its end."
  (loop with pieces = (list (encode-text (dialog-rest dialog)))
        for text = (decode-text (apply #'concatenate '(vector (unsigned-byte 8))
                                       (reverse pieces)))
        for told = (take-to-prompt dialog text)
        when told
          return told
        do (let ((piece (read-output-piece (dialog-program dialog) :seconds 60)))
             (unless piece
               (setf (dialog-rest dialog) "")
               (return text))

             (when (zerop (length piece))
               (error "the debugger says nothing after ~S" text))

             (push piece pieces))))

(defun send-words (dialog control &rest arguments)
  "Sends a command, written as for format, and does not wait."
  (send-input (dialog-program dialog) (format nil "~?~%" control arguments)))

(defun say (dialog control &rest arguments)
  "Sends a command and gives what is told up to the next prompt."
  (apply #'send-words dialog control arguments)
  (read-told dialog))

(defun check-says (dialog command &rest parts)
  "Sends a command, and each part has to stand in what is told, which it gives."
  (let ((told (say dialog "~A" command)))
    (apply #'check-parts told parts)

    told))

(defun check-lacks (text &rest parts)
  (dolist (part parts)
    (when (contains part text)
      (error "~S stands in ~S" part text))))

(defun set-stop (dialog text part &optional (condition ""))
  "Sets a stop at the only line of the program that holds the part."
  (say dialog "stop ~D ~A" (1+ (find-line text part)) condition))

(defun list-calls (dialog)
  "The functions that run, the innermost first."
  (loop for line in (split-lines (say dialog "calls"))
        for name = (subseq line 2)
        collect (subseq name 0 (search " at " name))))

;;; The processes

(defun find-debugger (dialog)
  (program-id (dialog-program dialog)))

(defun find-target (dialog)
  "The program that the debugger holds, or the emulator of its board."
  (first (list-children (find-debugger dialog))))

(defun interrupt (process)
  "Does what Ctrl+C does."
  (sb-posix:kill process sb-posix:sigint))

(defun await-end (process what)
  (check-that what (await (lambda () (not (is-alive process))))))

(defun end-dialog (dialog)
  "Ends the input. The debugger ends, and with it what it holds and the server. The base for test
drivers looks only later, since it would end them too."
  (let* ((debugger (find-debugger dialog))
         (targets (list-children debugger)))
    (close-input (dialog-program dialog))
    (await-end debugger "the debugger ends with its input")
    (check-same "programs that are left" (remove-if-not #'is-alive targets) '())

    (when (dialog-server dialog)
      (await-end (program-id (dialog-server dialog)) "the server ends with its client"))))

(defun check-end-code (dialog code)
  "The debugger has ended by itself, with this code."
  (check-same "the exit code of the debugger"
              (outcome-code (finish-program (dialog-program dialog)))
              code))

;;; Starting it

(defun call-with-dialog (function folder more)
  (with-program (program (list* (find-compiler) "debug" folder more)
                         :join-errors t
                         :seconds +longest-life+)
    (let ((dialog (make-dialog :program program)))
      (setf (dialog-first dialog) (read-told dialog))
      (funcall function dialog))))

(defmacro with-dialog ((dialog name text &rest options) &body body)
  "Binds a debugger that holds the program with this text. The options are those of make-project."
  `(call-with-dialog (lambda (,dialog) ,@body) (make-project ,name ,text ,@options) '()))

;;; The simulated Pico

(defparameter *server* (project-path "tests/boards/simulator/gdb_server.lisp"))

(defun prepare-simulator ()
  "Without this the first server of a fresh folder starts later than the tests wait for it."
  (let ((outcome (run-program (list "sbcl" "--script"
                                    (project-path "tests/boards/simulator/prepare.lisp"))
                              :seconds 300)))
    (unless (has-succeeded outcome)
      (error "the simulator does not start: ~A" (outcome-errors outcome)))))

(defun list-server-words (program place)
  "The command of a server for the program, at a path or a port."
  (list "sbcl" "--script" *server* program place))

(defun read-server-log (dialog)
  "All that the board has sent so far."
  (loop for piece = (read-output-piece (dialog-server dialog) :seconds 0)
        while (plusp (length piece))
        do (setf (dialog-log dialog) (join-texts (list (dialog-log dialog) (decode-text piece)))))

  (dialog-log dialog))

(defun kill-server (dialog)
  (sb-posix:kill (program-id (dialog-server dialog)) sb-posix:sigkill))

(defun call-with-pico-dialog (function name text board hole)
  (let* ((folder (make-project name text :board board :hole hole))
         (path (join-path *work-folder* "server.sock")))
    (with-program (server (list-server-words (find-program-file folder) path)
                          :input ""
                          :join-errors t
                          :seconds +longest-life+)
      (await-socket path)
      (call-with-dialog (lambda (dialog)
                          (setf (dialog-server dialog) server)
                          (funcall function dialog))
                        folder
                        (list path)))))

(defmacro with-pico-dialog ((dialog name text board &key hole) &body body)
  "Binds a debugger that is joined to the simulated board, a Pico or a Pico2."
  `(call-with-pico-dialog (lambda (,dialog) ,@body) ,name ,text ,board ,hole))
