;;;; Runs a program under gdb on a board of QEMU and finds how many bytes its stack takes.

(defpackage :interrupts-stack-depth
  (:use :cl :ves-base :interrupts-boards)
  (:export #:count-used-bytes))

(in-package :interrupts-stack-depth)

(defparameter *kept-for-a-fault* 512
  "At the start of RAM a fault of the core has a stack of its own.")

(defparameter *seconds-of-gdb* 60)

;; A path of a Unix socket may only be short, so it is given from the folder of the program.
(defparameter *socket* "gdb.sock")

(defparameter *memory-file* "memory.bin")

(defun list-machine-words (stack)
  (list "qemu-system-arm" "-M" (stack-facts-machine stack) "-icount" "shift=3,sleep=off"
        "-display" "none" "-monitor" "none" "-serial" "null"
        "-semihosting-config" "enable=on,target=native" "-S"
        "-chardev" (format nil "socket,path=~a,server=on,wait=off,id=g" *socket*)
        "-gdb" "chardev:g" "-kernel" "build/program"))

(defun list-debugger-orders (stack)
  (let ((sram (stack-facts-sram-place stack)))
    (list (format nil "target remote ~a" *socket*)
          "break finish"
          "continue"
          (format nil "dump binary memory ~a ~d ~d"
                  *memory-file* sram (+ sram (stack-facts-sram-size stack)))
          (format nil "printf \"top %u\\n\", *(unsigned int*)~d" (stack-facts-flash-place stack))
          "kill")))

(defun list-debugger-words (stack)
  (append (list "gdb-multiarch" "-nx" "-batch" "build/program")
          (loop for order in (list-debugger-orders stack)
                append (list "-ex" order))))

(defun await-socket (path)
  (loop repeat 400
        until (probe-file path)
        do (sleep 0.05)))

(defun run-under-debugger (stack folder)
  "What gdb says, after it has written RAM to a file in the folder."
  (with-program (machine (list-machine-words stack) :folder folder)
    (declare (ignore machine))

    (await-socket (join-path folder *socket*))

    (outcome-output (run-program (list-debugger-words stack)
                                 :folder folder
                                 :join-errors t
                                 :seconds *seconds-of-gdb*))))

(defun read-top (said)
  (loop for line in (split-lines said)
        for words = (split-words line)
        when (equal (first words) "top")
          return (parse-integer (second words))
        finally (error "gdb says nothing of the stack: ~a" (cut-text said 300))))

(defun count-used-bytes (board folder)
  "The bytes from the place where the stack begins to the lowest word that is not 0."
  (let* ((stack (board-stack board))
         (top (read-top (run-under-debugger stack folder)))
         (place (position-if #'plusp
                             (read-bytes (join-path folder *memory-file*))
                             :start *kept-for-a-fault*)))
    (- top (+ (stack-facts-sram-place stack) (logandc2 place 3)))))
