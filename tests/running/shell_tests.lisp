;;;; What a person sees of ves run in a shell.

(defpackage :shell-tests
  (:use :cl :ves-base :checks :projects))

(in-package :shell-tests)

(defparameter *fault*
  "total 3
total 8
total 16
fault[V0504]: an index was outside its list, at src/main.ves:6
            total = total +% readings[index]
                             ^^^^^^^^^^^^^^^
")

(defun run-project (name &optional (input ""))
  (run-ves (list "run" (copy-project name)) :input input))

(defun check-code (outcome wanted)
  (check-same "the exit code" (outcome-code outcome) wanted))

(defun test-log-in-a-shell ()
  (let ((outcome (run-project "ticker")))
    (check-code outcome 3)
    (check-same "the output" (outcome-output outcome) "")
    (check-same "the log"
                (outcome-errors outcome)
                (format nil "~{count ~D~%~}" '(1 2 3 4 5)))))

(defun test-keys-in-a-shell ()
  (let ((outcome (run-project "echo" (format nil "Ada~%"))))
    (check-code outcome 4)
    (check-same "the output" (outcome-output outcome) (format nil "name: Ada~%"))
    (check-same "the log" (outcome-errors outcome) "")))

(defun test-fault-in-a-shell ()
  (let ((outcome (run-project "fault")))
    (check-code outcome 1)
    (check-same "a fault in words" (outcome-errors outcome) *fault*)))

(defun test-errors-in-a-shell ()
  (let ((outcome (run-project "wrong")))
    (check-code outcome 1)
    (check-same "the first line"
                (first (split-lines (outcome-errors outcome)))
                "error[V0501]: sum may not fit in small")))

(defun test-a-stack-that-is-too-deep ()
  (let ((outcome (run-project "deep")))
    (check-code outcome 1)
    (check-parts (outcome-errors outcome) "V0424")))

(defparameter *in-order*
  "first
second
third
a name, iffault[
fault[V0504]: an index was outside its list, at src/main.ves:14
            value = list[length(line)]
                    ^^^^^^^^^^^^^^^^^^
")

(defun test-order-of-output-and-log-in-a-shell ()
  "Both go to one place here, as they do in a terminal."
  (let* ((words (list "sh" "-c" "exec \"$0\" run \"$1\" 2>&1"
                      (find-compiler) (copy-project "order")))
         (outcome (run-program words :input (format nil "Ada~%") :seconds 20)))
    (check-code outcome 1)
    (check-same "both in their order" (outcome-output outcome) *in-order*)))

(defun test-a-reader-that-leaves ()
  "The program ends when nobody reads what it prints."
  (let* ((words (list "sh" "-c" "\"$0\" run \"$1\" 2>&1 | head -c 20"
                      (find-compiler) (copy-project "flood")))
         (outcome (run-program words :seconds 20)))
    (check-same "the size of the output" (length (outcome-output outcome)) 20)))

(defparameter *caller-at-9* "called at src/main.ves:9
                Some(block) -> Pool::give(spare, block)
                               ^^^^^^^^^^^^^^^^^^^^^^^^
")

(defparameter *memory-fault*
  "the program reached outside its memory, at address 0x1230, at src/main.ves:2
        word: untrusted u32 = Memory::read(ram, address)
                              ^^^^^^^^^^^^^^^^^^^^^^^^^^
")

(defun test-fault-inside-the-library-in-a-shell ()
  "The code is there, and the line of the program that called the library."
  (let ((outcome (run-project "pool")))
    (check-code outcome 1)
    (check-parts (outcome-errors outcome)
                 "fault[V0704]: a buffer went back to a pool that it did not come from, at "
                 "core/pool.ves:"
                 *caller-at-9*)))

(defun test-each-fault-names-its-caller ()
  "Two reactors start again after a fault each, in turn."
  (let* ((outcome (run-project "pools"))
         (callers (loop for line in (split-lines (outcome-errors outcome))
                        when (starts-with "called at " line)
                          collect line)))
    (check-code outcome 1)
    (check-same "the callers"
                (subseq callers 0 (min 4 (length callers)))
                (loop for line in '(8 26 8 26)
                      collect (format nil "called at src/main.ves:~D" line)))))

(defun build-and-start (folder)
  "Runs the program as a person starts it by hand."
  (check-code (run-ves (list "build" folder)) 0)
  (run-program (list (join-path folder "build/program"))))

(defun test-a-program-started-by-hand-names-its-caller ()
  (let ((outcome (build-and-start (copy-project "pool"))))
    (check-code outcome 1)
    (check-same "the words"
                (outcome-errors outcome)
                (format nil "~A, called at src/main.ves:9~%"
                        "fault[V0704]: this check failed at core/pool.ves:48"))))

(defun test-a-program-started-by-hand-names-missing-memory ()
  (let ((outcome (build-and-start (copy-project "hole"))))
    (check-code outcome 1)
    (check-same "the words"
                (outcome-errors outcome)
                (format nil "begin~%fault[V0906]: no memory at address 0x1230~%"))))

(defun holds-watch (folder)
  "Whether the program has the words of the handler for missing memory."
  (check-code (run-ves (list "build" folder)) 0)
  (search (map 'vector #'char-code "no memory at address") (read-program folder)))

(defun test-only-a-program-with-raw-reads-watches-memory ()
  "One line prints, one takes its region from an allocator, and one reads an address."
  (check-that "hello has no handler" (not (holds-watch (copy-project "one_line"))))
  (check-that "a region of its own needs none" (not (holds-watch (copy-project "own_region"))))
  (check-that "a raw read has one" (holds-watch (copy-project "hole"))))

(defun test-an-address-without-memory ()
  (let ((outcome (run-project "hole")))
    (check-code outcome 1)
    (check-parts (outcome-errors outcome) "fault[V0906]: " *memory-fault*)
    (check-same "how often it is told" (count-if (lambda (line) (contains "V0906" line))
                          (split-lines (outcome-errors outcome)))
                1)
    (check-that "no word of a signal" (not (contains "stopped" (outcome-errors outcome))))))

(defun read-program (folder)
  (with-open-file (stream (join-path folder "build/program") :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)

      bytes)))

(defun test-a-program-is-the-same-from-run-and-build ()
  "What ves run keeps to name a line stays out of the program."
  (let ((folder (copy-project "pools")))
    (run-ves (list "run" folder))

    (let ((ran (read-program folder)))
      (run-ves (list "build" folder))
      (check-that "the same bytes"
                  (equalp ran (read-program folder))))))
