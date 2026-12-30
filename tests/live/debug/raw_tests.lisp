;;;; The registers of the processor and the memory at an address, as ves live tells them.

(defpackage :raw-tests
  (:use :cl :ves-base :ves-base/json :checks :live-debugger :made-projects :service))

(in-package :raw-tests)

(defparameter *boards*
  '((nil 19 "rip" "rsp" 16 nil)
    ("QemuVirt" 33 "pc" "sp" 8 (#x80000000 #x80100000))
    ("QemuVirt64" 33 "pc" "sp" 16 (#x80000000 #x80100000))
    ("FeatherF405" 16 "pc" "sp" 8 (#x08000000 #x20000000))
    ("QemuPC" 19 "rip" "rsp" 16 (#x02000000 #x02400000)))
  "How many registers there are, the names of two, the digits of each, and where the program and the
data begin.")

(defun read-hexadecimal (text)
  (check-that (format nil "~S begins with 0x" text) (eql (mismatch "0x" text) 2))
  (parse-integer text :start 2 :radix 16))

(defun read-memory (service address count)
  "The bytes as hexadecimal digits."
  (read-field (ask service "memory" "address" (format nil "0x~(~X~)" address) "count" count)
              "bytes"))

(defun pause-board-program (service board)
  (build-kept service "raw" (read-source "kept_hello") :board board)
  (ask service "run")
  (await-text service "running for")
  (ask service "pause")
  (await-state service "paused"))

(defun check-places (counter pointer starts)
  (destructuring-bind (code data) starts
    (check-that (format nil "the program stands at ~X" counter)
                (<= code counter (+ code #x100000)))
    (check-that (format nil "the stack is at ~X" pointer)
                (<= data pointer (+ data #x1000000)))))

(defun check-raw (service count counter-name pointer-name digits starts)
  (let* ((registers (read-field (ask service "registers") "registers"))
         (texts (read-fields registers "value"))
         (counter (read-hexadecimal (read-field (find-named registers counter-name) "value")))
         (pointer (read-hexadecimal (read-field (find-named registers pointer-name) "value"))))
    (check-same "how many registers" (length registers) count)
    (check-that (format nil "~D digits in each" digits)
                (every (lambda (text) (= (length text) (+ 2 digits))) texts))

    (when starts
      (check-places counter pointer starts))

    (check-same "a whole block" (length (read-memory service counter 1024)) 2048)
    (check-same "its first bytes"
                (read-memory service counter 4)
                (subseq (read-memory service counter 1024) 0 8))
    (check-same "one byte of the stack" (length (read-memory service pointer 1)) 2)))

(defun test-raw-registers-and-memory ()
  (loop for (board . wanted) in *boards*
        do (with-service (service)
             (pause-board-program service board)
             (apply #'check-raw service wanted)
             (ask service "continue")
             (await-text service "running for")
             (ask service "stop"))))

(defun test-raw-memory-holds-what-the-program-wrote ()
  (dolist (board '("QemuVirt" "QemuVirt64"))
    (let ((text (read-source "registers")))
      (with-service (service)
        (build-kept service "written" text :board board)
        (set-stops service (find-line text "turns = turns"))
        (ask service "run")
        (await-pause service "line")
        (check-same "the settings" (read-memory service #x00101008 4) "55000102")
        (check-same "the limit" (read-memory service #x0010100C 4) "70110100")
        (ask service "stop")))))

(defun check-refused-memory (service code address count)
  (check-same (format nil "~S bytes at ~S" count address)
              (refusal-code service "memory" "address" address "count" count)
              code))

(defun test-raw-requests-that-are-refused ()
  (with-service (service)
    (check-same "registers with no program" (refusal-code service "registers") 4)
    (check-same "memory with no program"
                (refusal-code service "memory" "address" "0x1000" "count" 4)
                4)
    (pause-board-program service nil)

    (loop for address in '("" "0x" "1000" "0x12g4" "x1000" "0x11112222333344445" 4096)
          do (check-refused-memory service 3 address 4))

    (loop for count in '(0 1025 -1 1.5 "4")
          do (check-refused-memory service 3 "0x1000" count))

    (loop for address in '("0x0" "0x8" "0xffffffffffffffff" "0xFFFFFFFFFFFFFFF0")
          do (check-refused-memory service 6 address 4))

    (check-same "memory without an address" (refusal-code service "memory" "count" 4) 3)
    (check-same "memory without a count" (refusal-code service "memory" "address" "0x1000") 3)

    (ask service "continue")
    (check-same "registers while it runs" (refusal-code service "registers") 4)
    (check-refused-memory service 4 "0x1000" 4)
    (ask service "stop")))
