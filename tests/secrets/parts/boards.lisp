;;;; The boards of QEMU on which these tests run: their registers, interrupts and resets.

(defpackage :secret-boards
  (:use :cl :ves-base :remote-core)
  (:export #:board #:board-name #:board-general-registers #:board-register-size
           #:board-program-counter #:board-stack-pointer #:board-first-argument
           #:board-memory-start #:board-fault-room-size #:board-shows-clock
           #:*feather* #:find-virt-board #:call-with-board #:with-board
           #:read-link #:read-registers #:write-registers #:jump-to-nowhere
           #:raise-interrupt #:ask-for-reset #:find-first-instruction))

(in-package :secret-boards)

(defparameter *steady-time* '("-icount" "shift=3,sleep=off")
  "An instruction takes the same time in each run.")

(defstruct board
  "Registers are named by the numbers that they have for GDB. An interrupt comes when its value is
written to its place. On a board that shows the clock, a few bytes hold the time of a restart."
  name
  machine-words
  program-counter
  stack-pointer
  link-register
  first-argument
  general-registers
  (register-size 4)
  interrupt-place
  interrupt-value
  memory-start
  fault-room-size
  shows-clock
  find-first
  ask-for-reset)

(defparameter *feather*
  (make-board :name "FeatherF405"
              :machine-words '("qemu-system-arm" "-M" "netduinoplus2" "-nographic")
              :program-counter 15
              :stack-pointer 13
              :link-register 14
              :first-argument 0
              :general-registers (append (loop for number below 13
                                               collect (cons (format nil "r~d" number) number))
                                         '(("lr" . 14)))
              :interrupt-place #xE000ED04
              :interrupt-value (ash 1 26)
              :memory-start #x20000000
              :fault-room-size 288
              :find-first (lambda (core)
                            (logandc2 (read-word core #x08000004) 1))
              :ask-for-reset (lambda (core)
                               (write-word core #xE000ED0C #x05FA0004))))

(defun list-names (letter first last start)
  "Names such as s2 to s11 with their numbers, which begin at start."
  (loop for index from first to last
        for number from start
        collect (cons (format nil "~a~d" letter index) number)))

(defparameter *virt-registers*
  (append '(("ra" . 1))
          (list-names "t" 0 2 5)
          (list-names "s" 0 1 8)
          (list-names "a" 0 7 10)
          (list-names "s" 2 11 18)
          (list-names "t" 3 6 28))
  "All that hold values. The stack pointer and the two that never change are left out.")

(defun find-virt-board (bits)
  "QemuVirt or QemuVirt64."
  (make-board :name (if (= bits 32) "QemuVirt" "QemuVirt64")
              :machine-words (list (format nil "qemu-system-riscv~d" bits)
                                   "-M" "virt" "-bios" "none" "-nographic")
              :program-counter 32
              :stack-pointer 2
              :link-register 1
              :first-argument 10
              :general-registers *virt-registers*
              :register-size (floor bits 8)
              :interrupt-place #x02000000
              :interrupt-value 1
              :memory-start #x80100000
              :fault-room-size (* 16 bits)
              :shows-clock t
              :find-first (constantly #x80000000)
              :ask-for-reset #'reset-board))

(defun call-with-board (function board program)
  (let* ((port (find-free-port))
         (words (append (board-machine-words board)
                        '("-monitor" "none" "-serial" "none")
                        *steady-time*
                        (list "-kernel" program "-S" "-gdb" (format nil "tcp:127.0.0.1:~d" port)))))
    (with-program (machine words)
      (close-input machine)

      (with-core (core port (board-program-counter board))
        (funcall function core)))))

(defmacro with-board ((core board program) &body body)
  "Binds the core of a board that holds the program and has not run yet."
  `(call-with-board (lambda (,core) ,@body) ,board ,program))

(defun read-link (core board)
  "Where the function that runs goes back to. Thumb marks such a place with an odd number."
  (logandc2 (read-register core (board-link-register board)) 1))

(defun read-registers (core board)
  (loop for (nil . number) in (board-general-registers board)
        collect (read-register core number)))

(defun write-registers (core board values)
  (loop for (nil . number) in (board-general-registers board)
        for value in values
        do (write-register core number value (board-register-size board))))

(defun jump-to-nowhere (core board)
  "Sends the core to a place that holds no code, which is a fault."
  (write-register core (board-program-counter board) #xE0000000 (board-register-size board)))

(defun raise-interrupt (core board)
  (write-word core (board-interrupt-place board) (board-interrupt-value board)))

(defun ask-for-reset (core board)
  (funcall (board-ask-for-reset board) core))

(defun find-first-instruction (core board)
  "Where the program begins after a reset."
  (funcall (board-find-first board) core))
