;;;; ves ends with the program that started it, also when nobody tells it so.

(defpackage :caller-tests
  (:use :cl :ves-base :checks :parts :processes :played-board :cases))

(in-package :caller-tests)

(defparameter *caller* (join-path (this-folder) "start_and_wait.lisp"))
(defparameter *spoken* "running for 1 s")

(defun name-said-file ()
  (join-path *work-folder* "said.txt"))

(defun read-said ()
  (if (is-file (name-said-file))
      (read-text (name-said-file))
      ""))

(defun await-sentence (sentence)
  (check-that (format nil "~S comes" sentence)
              (await (lambda () (contains sentence (read-said)))
                     :seconds 30)))

(defun check-that-all-live (numbers)
  "They go on while the caller does."
  (sleep 1.5)
  (check-that (format nil "all go on, after ~S" (read-said))
              (every #'is-alive numbers)))

(defun end-caller (caller)
  "Ends the caller alone. The base for test drivers looks only later, since it would end all."
  (close-input caller)
  (check-that "the caller ends"
              (await (lambda () (not (is-alive (program-id caller)))))))

(defun end-all (numbers)
  (dolist (number numbers)
    (when (is-alive number)
      (sb-posix:kill number sb-posix:sigkill))))

(defun check-common-end (caller numbers)
  (unwind-protect
       (progn
         (check-that-all-live numbers)
         (end-caller caller)
         (check-that "all end with their caller"
                     (await (lambda () (notany #'is-alive numbers)))))
    (end-all numbers)))

(defun check-end-with-caller (command sentence)
  "Gives the numbers of the programs that the command had started when it said the sentence."
  (with-program (caller (list "sbcl" "--script" *caller* (name-said-file) (find-compiler) command)
                        :folder *light*
                        :seconds 100)
    (let ((number (parse-integer (read-output-line caller :seconds 20))))
      (await-sentence sentence)

      (let ((children (list-children number)))
        (check-common-end caller (cons number children))

        children))))

(defun test-listen-ends-with-its-caller-while-it-waits ()
  (with-plain-board (board)
    (check-end-with-caller "listen" "Waiting for one")))

(defun test-listen-ends-with-its-caller-while-a-board-speaks ()
  (with-plain-board (board)
    (show-port board)
    (check-end-with-caller "listen" *spoken*)))

(defun test-put-ends-with-its-caller ()
  (with-plain-board (board)
    (check-end-with-caller "put" "Hold BOOTSEL")))

(defun check-that-put-ran (children)
  (check-that "ves run had started ves put" children))

(defun test-run-ends-with-its-caller ()
  (with-plain-board (board)
    (show-drive board)
    (check-that-put-ran (check-end-with-caller "run" *spoken*))))

(defun test-run-ends-with-its-caller-while-it-waits ()
  (with-plain-board (board)
    (check-that-put-ran (check-end-with-caller "run" "Hold BOOTSEL"))))
