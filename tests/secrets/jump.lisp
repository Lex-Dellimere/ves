;;;; Jumps from a program that holds a key to the next one, and looks at what is still there.

(defpackage :next-program
  (:use :cl :ves-base :remote-core :secret-boards :secret-projects)
  (:export #:test-jump #:test-jump-on-virt))

(in-package :next-program)

(defparameter *feather-memories* '((#x20000000 . #x1C000) (#x10000000 . #x10000)))

(defparameter *kept-memory* '(#x2001C000 . #x400)
  "The region noinit. A program puts a value there to outlive it, so the key has to stay.")

(defparameter *virt-memories* '((#x80100000 . #x20000)))

(defparameter *extra-virt-registers* '(("sp" . 2) ("gp" . 3) ("tp" . 4)))

(defstruct state
  "What the next program finds at its first instruction."
  registers
  memories
  kept)

(defun read-memories (core memories)
  (loop for (start . size) in memories
        collect (read-memory core start size)))

(defun list-named-registers (core numbers)
  (loop for (name . number) in numbers
        collect (cons name (read-register core number))))

(defun read-feather-state (compiler folder key)
  "The board stands on the first instruction already when it starts, and comes there again."
  (with-board (core *feather* (build-for-board compiler "jump" *feather* folder key))
    (run-to core (find-first-instruction core *feather*))

    (unless (= (read-register core (board-stack-pointer *feather*)) (read-word core #x08000000))
      (error "the next program starts with another stack pointer"))

    (make-state :registers (list-named-registers core (board-general-registers *feather*))
                :memories (read-memories core *feather-memories*)
                :kept (read-memories core (list *kept-memory*)))))

(defun read-virt-state (compiler board folder key)
  "The board starts in its own memory, comes to the program and then to the next one."
  (with-board (core board (build-for-board compiler "jump_virt" board folder key))
    (run-to core (find-first-instruction core board) 2)

    (let ((numbers (append (board-general-registers board)
                           *extra-virt-registers*
                           (list (cons "mscratch"
                                       (find-register-number core "riscv-csr.xml" "mscratch"))))))
      (make-state :registers (list-named-registers core numbers)
                  :memories (read-memories core *virt-memories*)))))

(defun count-different-bytes (one two)
  (loop for one-byte across one
        for other-byte across two
        count (/= one-byte other-byte)))

(defun compare-states (memories one two)
  "A text for each register and each memory in which the two keys leave something else."
  (append (loop for (name . value) in (state-registers one)
                for (nil . other-value) in (state-registers two)
                unless (= value other-value)
                  collect (format nil "leaves the register ~a" name))
          (loop for (start . nil) in memories
                for bytes in (state-memories one)
                for other-bytes in (state-memories two)
                for count = (count-different-bytes bytes other-bytes)
                when (plusp count)
                  collect (format nil "leaves ~d bytes in the memory from #x~x on" count start))))

(defun count-looks (state)
  (+ (length (state-registers state)) (length (state-memories state))))

(defun test-jump (compiler)
  (destructuring-bind (one two)
      (run-with-keys (lambda (folder key) (read-feather-state compiler folder key)))
    (values (1+ (count-looks one))
            (append (compare-states *feather-memories* one two)
                    (when (equalp (state-kept one) (state-kept two))
                      (list "loses the value in the region noinit"))))))

(defun test-jump-on-virt (compiler)
  (loop for bits in '(32 64)
        for board = (find-virt-board bits)
        for (one two) = (run-with-keys (lambda (folder key)
                                         (read-virt-state compiler board folder key)))
        sum (count-looks one) into total
        append (loop for complaint in (compare-states *virt-memories* one two)
                     collect (format nil "~a ~a" (board-name board) complaint))
          into complaints
        finally (return (values total complaints))))
