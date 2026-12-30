;;;; Runs a program on a bare board under gdb and finds the lowest word that its stack wrote.

(defpackage :deepest-stack
  (:use :cl :ves-base :boards)
  (:export #:find-deepest-word))

(in-package :deepest-stack)

(defparameter *seconds-until-it-listens* 20)

(defun list-machine-words (board program socket)
  (append (board-bare-machine board)
          (list "-serial" "null" "-icount" "shift=3,sleep=off" "-display" "none" "-monitor" "none"
                "-S" "-chardev" (format nil "socket,path=~a,server=on,wait=off,id=g" socket)
                "-gdb" "chardev:g" "-kernel" program)))

(defun list-debugger-words (board program socket dump)
  "Runs the program to its end and writes the room of the stack to a file."
  (let ((start (board-stack-start board)))
    (append (list "gdb-multiarch" "-nx" "-batch" program)
            (loop for order in (list (format nil "target remote ~a" socket)
                                     "break finish"
                                     "continue"
                                     (format nil "dump binary memory ~a ~d ~d"
                                             dump start (+ start (board-stack-size board)))
                                     "kill")
                  append (list "-ex" order)))))

(defun await-socket (socket)
  (loop repeat (* 20 *seconds-until-it-listens*)
        until (probe-file socket)
        do (sleep 0.05)))

(defun dump-room (board folder dump)
  "What gdb says, after it has written the room to the file."
  (let ((program (program-path folder))
        (socket (join-path folder "gdb.sock")))
    (with-program (machine (list-machine-words board program socket))
      (declare (ignore machine))

      (await-socket socket)
      (let ((outcome (run-program (list-debugger-words board program socket dump)
                                  :join-errors t
                                  :seconds 60)))
        ;; A folder with a socket in it cannot be copied.
        (when (probe-file socket)
          (delete-path socket))

        (outcome-output outcome)))))

(defun find-deepest-word (folder board)
  "The place in the room of the lowest word that is not 0 once the program has ended."
  (let* ((dump (join-path folder "memory.bin"))
         (said (dump-room board folder dump)))
    (unless (is-file dump)
      (error "gdb wrote no memory: ~a" (cut-text said 300)))

    (let ((place (position-if #'plusp (read-bytes dump) :start (board-fault-room board))))
      (unless place
        (error "the room of the stack holds no word"))

      (logandc2 place 3))))
