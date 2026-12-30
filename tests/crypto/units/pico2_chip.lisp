;;;; A program on the simulated Pico 2, with models of units that the simulator lacks.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(when (find-package :octets)
  (error "the simulator has to load before the models, since both have a package named OCTETS"))

(load (ves-base:project-path "tests/boards/simulator/load_simulator.lisp"))
(rename-package :octets :simulator-octets)

(defpackage :pico2-chip
  (:use :cl)
  (:import-from :core-state #:run-stopped #:stop-reason #:register #:core-cycles #:stop-run
                #:+never+)
  (:import-from :chip-state #:chip-core #:chip-memory #:memory-ram #:+ram+ #:chip-world
                #:world-end)
  (:import-from :usb-host #:host-plan #:plan-open-at #:host-received)
  (:import-from :chip-parts #:make-part #:add-part #:stored-offset #:stored-size #:stored-value
                #:stored-kind)
  (:import-from :core-run #:run-core)
  (:import-from :elf-image #:load-image #:name-address)
  (:export #:stop-run #:board #:load-board #:read-cycles #:pass-time #:attach-model #:end-test
           #:run-to-end #:board-end #:is-ended-by-test #:read-program-place
           #:open-cable #:limit-time #:read-printed
           #:read-general-registers #:read-used-stack))

(in-package :pico2-chip)

(defconstant +stack-pointer+ 13)
(defconstant +program-counter+ 15)

(defparameter *test-end* "the test ends")

(defstruct board
  "top is where the stack starts, and end why the run stopped."
  chip image top end)

(defun board-core (board)
  (chip-core (board-chip board)))

(defun load-board (program)
  "A chip that stands at the first instruction of a program."
  (let ((chip (pico2:make-pico2))
        (image (load-image program)))
    (board-run:load-program chip program image)

    (make-board :chip chip
                :image image
                :top (register (chip-core chip) +stack-pointer+))))

(defun read-cycles (board)
  (core-cycles (board-core board)))

(defun pass-time (board cycles)
  "Time in which the program does not run, as in an interrupt."
  (core-state:pass-cycles (board-core board) cycles))

(defun attach-model (board key read write &optional (reset (constantly nil)))
  "read takes the offset of a register, and write an offset, a size, a value and what the address
does with the value, where 0 stores it."
  (add-part (board-chip board)
            (make-part :key key
                       :reset reset
                       :read read
                       :write (lambda (store)
                                (funcall write (stored-offset store) (stored-size store)
                                         (stored-value store) (stored-kind store))
                                t))))

(defun end-test ()
  "Ends the run once the program has answered."
  (stop-run "~A" *test-end*))

(defun is-ended-by-test (board)
  (string= (board-end board) *test-end*))

(defun read-program-place (board)
  "The address of the next instruction."
  (register (board-core board) +program-counter+))

(defun describe-stop (board reason)
  (if (string= reason *test-end*)
      reason
      (format nil "~A, at ~A" reason
              (name-address (board-image board) (read-program-place board)))))

(defun run-to-end (board &optional before-step)
  "Runs to the end. before-step is called ahead of each instruction, which makes a run slow."
  (let ((core (board-core board)))
    (setf (board-end board)
          (handler-case (if before-step
                            (loop (funcall before-step)
                                  (run-core core 1))
                            (run-core core +never+))
            (run-stopped (stop)
              (describe-stop board (stop-reason stop)))))))

(defun limit-time (board seconds)
  "The time on the board at which a run ends."
  (setf (world-end (chip-world (board-chip board))) (coerce seconds 'double-float)))

(defun find-computer (board)
  "The computer at the other end of the USB cable."
  (pico2:find-host (board-chip board)))

(defun open-cable (board seconds)
  "When a program on the computer opens the port of the board."
  (setf (plan-open-at (host-plan (find-computer board))) (coerce seconds 'double-float)))

(defun read-printed (board)
  "The bytes that the computer has read."
  (host-received (find-computer board)))

(defun read-general-registers (board)
  "The words of all registers but the program counter."
  (loop for number below +program-counter+
        collect (register (board-core board) number)))

(defun read-used-stack (board)
  "The memory from its start up to where the stack started."
  (subseq (memory-ram (chip-memory (board-chip board))) 0 (- (board-top board) +ram+)))

(provide :pico2-chip)
