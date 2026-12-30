;;;; The steps that the second compiler has to pass. Each says what is wrong, or NIL.

(in-package :second-build)

(defparameter *most-lines* 12)

(defstruct step-of-test
  "A driver of tests and what it gets beside the compiler. Some tests may differ, since the
comparisons take time and the clock decides what they print. Others may say a text of may-say, since
the comparisons stand between a check and its proof."
  name
  driver
  (words '())
  (environment '())
  (may-differ '())
  (may-say '()))

(defparameter *steps*
  (list (make-step-of-test :name "programs" :driver "run_programs.lisp")
        (make-step-of-test :name "programs on Thumb" :driver "run_programs.lisp"
                           :environment '(("TARGET" . "LinuxThumb") ("RUN" . "qemu-arm")))
        (make-step-of-test :name "reference" :driver "reference/run.lisp"
                           :may-say '("does not build: V1515"))
        (make-step-of-test :name "boards" :driver "run_boards.lisp"
                           :may-differ '("whole_lines" "pico2_whole_lines"))
        (make-step-of-test :name "random programs" :driver "run_random.lisp"
                           :words '("--minutes" "0.2"))))

(defun list-last-lines (text)
  (let ((lines (split-lines text)))
    (last lines *most-lines*)))

(defun is-allowed (step line)
  "Whether a line such as FAIL whole_lines names a test that may differ, or says what it may say."
  (or (member (second (split-words line)) (step-of-test-may-differ step) :test #'string=)
      (some (lambda (text) (contains text line)) (step-of-test-may-say step))))

(defun may-fail (step outcome)
  "Whether only tests failed that may."
  (let ((failures (remove-if-not (lambda (line) (starts-with "FAIL " line))
                                 (split-lines (outcome-output outcome)))))
    (and failures
         (every (lambda (line) (is-allowed step line)) failures))))

(defun run-step (step compiler)
  "Runs a driver with the second compiler."
  (let ((outcome (run-program (append (list "sbcl" "--script"
                                            (project-path "tests" (step-of-test-driver step)))
                                      (step-of-test-words step))
                              :environment (cons (cons "VES" compiler)
                                                 (step-of-test-environment step))
                              :join-errors t)))
    (unless (or (has-succeeded outcome) (may-fail step outcome))
      (format nil "~{~a~^~%  ~}" (list-last-lines (outcome-output outcome))))))

(defun judge-own-bytes (compiler second-compiler work)
  "The compiler is the largest program there is. Once it compares its own names, it has to build
itself with the same bytes and may not end with a fault."
  (let* ((plain-folder (join-path work "plain"))
         (plain-compiler (make-compiler compiler plain-folder))
         (comparing-compiler (join-path plain-folder "build" "comparing")))
    (copy-file (build-sources second-compiler plain-folder) comparing-compiler)

    (let ((again (build-sources comparing-compiler plain-folder)))
      (unless (has-same-bytes plain-compiler again)
        "the compiler gives other bytes once it compares its names"))))
