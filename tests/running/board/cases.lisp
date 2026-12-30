;;;; A board to play with, a project for it, and the commands of ves that run beside the test.

(defpackage :cases
  (:use :cl :ves-base :checks :parts :made-projects :private-view :played-board :plain-program
        :simulated-program)
  (:import-from :drives #:list-small-options)
  (:export #:with-plain-board #:with-simulated-board
           #:*light* #:write-project #:read-build-file #:read-built-program
           #:run-light #:check-code #:check-said #:check-taken #:put-light
           #:with-command #:await-output #:await-errors #:command-program #:command-errors))

(in-package :cases)

(defvar *light* nil "The folder of the project that the test puts on the board.")

(defun read-build-file (&rest words)
  "The usual build.ves of a project for the Pico 2, with words replaced."
  (apply #'read-pico-build "Pico2" words))

(defun write-project (text &key (build (read-build-file "Flow" "Errors")))
  (make-project "light" text :build build))

(defun put-in-path (folder)
  "Puts the program udisksctl of the test before the one of this computer."
  (let ((programs (join-path folder "bin")))
    (copy-file (join-path (this-folder) "udisksctl.lisp") (join-path programs "udisksctl"))
    (sb-posix:setenv "PATH"
                     (format nil "~A:~A" programs (sb-ext:posix-getenv "PATH"))
                     1)))

(defun call-with-board (function board)
  (make-private-view *work-folder*)
  (put-in-path *work-folder*)
  (start-playing board)

  (let ((*light* (write-project (read-source "hello"))))
    (multiple-value-prog1 (funcall function board)
      (stop-playing board))))

(defmacro with-plain-board ((board &rest options) &body body)
  "Binds a board whose program only writes some lines."
  `(call-with-board (lambda (,board)
                      (declare (ignorable ,board))
                      ,@body)
                    (make-plain-board *work-folder* ,@options)))

(defmacro with-simulated-board ((board program &optional (kind "Pico2")) &body body)
  "Binds a board that runs its programs on the simulated chip, and what the test may ask of them.
The kind is Pico or Pico2."
  `(let ((,program (make-simulated-program)))
     (call-with-board (lambda (,board)
                        (declare (ignorable ,board))
                        ,@body)
                      (make-simulated-board *work-folder* ,program
                                            :drive-options (when (string= ,kind "Pico")
                                                             (list-small-options))))))

;;; Commands that run to their end

(defun run-light (&rest words)
  "Runs ves in the folder of the project."
  (run-program (cons (find-compiler) words) :folder *light* :seconds 80))

(defun check-code (outcome wanted)
  (check-same (format nil "the exit code after ~S" (outcome-errors outcome))
              (outcome-code outcome)
              wanted))

(defun check-said (outcome &rest parts)
  (apply #'check-parts (outcome-errors outcome) parts))

(defun read-built-program ()
  (read-bytes (join-path *light* "build/program.uf2")))

(defun check-taken (board bytes)
  "The bytes are those of a program, or NIL when the board has to stay without one."
  (check-that (if bytes
                  "the board took this program"
                  "the board took no program")
              (equalp (played-board-taken board) bytes)))

(defun put-light (board)
  "Puts the project on the board, which has to take it. Gives the outcome."
  (let ((outcome (run-light "put")))
    (check-code outcome 0)
    (check-taken board (read-built-program))

    outcome))

;;; Commands that run beside the test

(defstruct command
  "A program and what it has said so far."
  program
  (output "")
  (errors ""))

(defun note-errors (command bytes)
  (setf (command-errors command)
        (join-texts (list (command-errors command) (decode-text bytes)))))

(defun listen-on (command)
  "Reads what comes in the next moment."
  (let ((bytes (read-output-piece (command-program command) :seconds 0.05)))
    (cond (bytes
           (setf (command-output command)
                 (join-texts (list (command-output command) (decode-text bytes)))))
          (t (sleep 0.05)))))

(defun await-said (command read-said words seconds)
  (check-that (format nil "~S comes, after ~S and ~S"
                      words (command-output command) (command-errors command))
              (await (lambda ()
                       (listen-on command)
                       (contains words (funcall read-said command)))
                     :seconds seconds)))

(defun await-output (command words &key (seconds 15))
  (await-said command #'command-output words seconds))

(defun await-errors (command words &key (seconds 15))
  (await-said command #'command-errors words seconds))

(defun call-with-command (function words)
  (let ((command (make-command)))
    (with-program (program (cons (find-compiler) words)
                           :folder *light*
                           :seconds 140
                           :take-error-piece (lambda (bytes)
                                               (note-errors command bytes)))
      (setf (command-program command) program)
      (funcall function command))))

(defmacro with-command ((command &rest words) &body body)
  "Runs ves with these words in the folder of the project while the body runs."
  `(call-with-command (lambda (,command) ,@body) (list ,@words)))
