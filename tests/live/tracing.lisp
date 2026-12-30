;;;; Runs ves trace and ves replay on a project, on this computer or on the simulated Pico 2.

(defpackage :tracing
  (:use :cl :ves-base :checks :dialog :made-projects :processes :sockets)
  (:export #:trace-program #:replay-program #:run-on-project
           #:trace-on-board #:replay-on-board #:find-server-path #:with-board-server
           #:read-trace #:read-project-file #:write-project-file #:change-file #:find-trace-line
           #:list-trace-events #:check-errors))

(in-package :tracing)

(defparameter *trace* "build/program.trace")

;;; Files of the project

(defun read-project-file (folder name)
  (read-text (join-path folder name)))

(defun write-project-file (folder name text)
  "Gives the path."
  (write-text (join-path folder name) text))

(defun read-trace (folder)
  (read-project-file folder *trace*))

(defun change-file (folder old new &optional (name *trace*))
  "Changes the first place of the old text, which has to be there."
  (let* ((text (read-project-file folder name))
         (place (search old text)))
    (unless place
      (error "~S does not stand in ~A" old name))

    (write-project-file folder
                        name
                        (join-texts (list (subseq text 0 place)
                                          new
                                          (subseq text (+ place (length old))))))))

(defun find-trace-line (folder part)
  "The number of the only line of the trace that holds the part, counted from 1."
  (let ((numbers (loop for line in (split-lines (read-trace folder))
                       for number from 1
                       when (contains part line)
                         collect number)))
    (check-same (format nil "how many lines hold ~A" part) (length numbers) 1)

    (first numbers)))

(defun list-trace-events (folder &rest names)
  "The lines of the trace that begin with one of these names, without their times."
  (loop for line in (nthcdr 2 (split-lines (read-trace folder)))
        for event = (subseq line (1+ (position #\Space line)))
        when (member (first (split-words event)) names :test #'string=)
          collect event))

;;; Runs on this computer

(defun check-errors (outcome &rest parts)
  "Each part has to stand in what the program said about itself."
  (apply #'check-parts (outcome-errors outcome) parts))

(defun run-on-project (command folder &key words (input "") code)
  "Runs the compiler in the folder of the project. Without a code any end is right."
  (let ((outcome (run-program (list* (find-compiler) command folder words)
                              :input input
                              :folder folder
                              :seconds 60)))
    (when (and code (not (eql (outcome-code outcome) code)))
      (error "ves ~A ended with ~A: ~A" command (outcome-code outcome) (outcome-errors outcome)))

    outcome))

(defun trace-program (folder &key words (input "") (code 0))
  (run-on-project "trace" folder :words words :input input :code code))

(defun replay-program (folder &key words (code 0))
  (run-on-project "replay" folder :words words :code code))

;;; Runs on the simulated Pico 2, whose server takes one client and ends with it

(defun find-server-path (folder)
  "It stands beside the project and has a short name, since the path of a socket has a limit."
  (join-path (folder-of folder) "server.sock"))

(defun list-server-command (folder inputs)
  "The inputs are lines of a trace that come from outside, or an empty text."
  (append (list-server-words (find-program-file folder) (find-server-path folder))
          (unless (string= inputs "")
            (list (write-project-file folder "outside.lines" inputs)))))

(defun call-with-board-server (function folder inputs)
  (let ((path (find-server-path folder)))
    (with-program (server (list-server-command folder inputs) :input "" :seconds 120)
      (await-socket path)

      (multiple-value-prog1 (funcall function)
        (check-that "the server ends with its client"
                    (await (lambda () (not (is-alive (program-id server))))))
        (delete-path path)))))

(defmacro with-board-server ((folder &key (inputs "")) &body body)
  "A server for the program of the project runs beside the body, and has to end with it."
  `(call-with-board-server (lambda () ,@body) ,folder ,inputs))

(defun run-on-board (command folder words inputs input code)
  (with-board-server (folder :inputs inputs)
    (run-on-project command folder
                    :words (cons (find-server-path folder) words)
                    :input input
                    :code code)))

(defun trace-on-board (folder &key words (inputs "") (code 0))
  (run-on-board "trace" folder words inputs "" code))

(defun replay-on-board (folder &key words (input "") (code 0))
  (run-on-board "replay" folder words "" input code))
