;;;; Divides by random fixed numbers and compares quotients and rests with exact ones.
;;;; VES=COMPILER TARGET=NAME RUN=EMULATOR SEED=NUMBER sbcl --script run.lisp [PROGRAMS]
(require "asdf")
(load (merge-pathnames "cases.lisp" *load-truename*))
(load (merge-pathnames "program.lisp" *load-truename*))

(defpackage :division-test
  (:use :common-lisp :division-cases :division-program))

(in-package :division-test)

(defparameter *root* (uiop:pathname-parent-directory-pathname
                      (uiop:pathname-parent-directory-pathname
                       (uiop:pathname-directory-pathname *load-truename*))))
(defparameter *divisions-in-a-program* 60)
(defparameter *jobs* 4)

(defstruct setting
  compiler
  target
  emulator
  seed)

(defstruct job
  number
  folder
  divisions
  process)

(defun read-word (name otherwise)
  (let ((word (uiop:getenv name)))
    (if (or (null word) (string= word ""))
        otherwise
        word)))

(defun read-setting ()
  (let ((seed (read-word "SEED" nil)))
    (make-setting :compiler (read-word "VES" (namestring (merge-pathnames "build/ves" *root*)))
                  :target (read-word "TARGET" "LinuxX86_64")
                  :emulator (read-word "RUN" nil)
                  :seed (if seed
                            (parse-integer seed)
                            (random (ash 1 48) (make-random-state t))))))

(defun prepare-job (setting folder number)
  "Each program has numbers of its own that follow from the seed."
  (let* ((chance (sb-ext:seed-random-state (+ (* 1000 (setting-seed setting)) number)))
         (divisions (loop repeat *divisions-in-a-program*
                          collect (choose-division chance)))
         (place (uiop:subpathname folder (format nil "~d/" number))))
    (write-program place (setting-target setting) divisions)
    (make-job :number number :folder place :divisions divisions)))

(defun start-build (setting job)
  (setf (job-process job)
        (uiop:launch-program (list (setting-compiler setting)
                                   "build"
                                   (namestring (job-folder job)))
                             :output (uiop:subpathname (job-folder job) "messages.txt")
                             :error-output :output)))

(defun run-program-of (setting job)
  "The lines that the built program prints."
  (let ((program (namestring (uiop:subpathname (job-folder job) "build/program")))
        (emulator (uiop:split-string (or (setting-emulator setting) ""))))
    (uiop:split-string
     (nth-value 1 (uiop:run-program (append (remove "" emulator :test #'string=)
                                            (list program))
                                    :error-output '(:string :stripped t)
                                    :external-format :latin-1
                                    :ignore-error-status t))
     :separator '(#\Newline))))

(defun compare-totals (job lines)
  "What went wrong, one text for each divisor."
  (let ((divisions (job-divisions job)))
    (if (= (length lines) (length divisions))
        (loop for line in lines
              for division in divisions
              unless (string= line (format nil "~d" (find-total division)))
                collect (format nil "program ~d: ~a" (job-number job) (describe-division division)))
        (list (format nil "program ~d prints ~d totals of ~d"
                      (job-number job)
                      (length lines)
                      (length divisions))))))

(defun finish-job (setting job)
  (if (zerop (uiop:wait-process (job-process job)))
      (compare-totals job (run-program-of setting job))
      (list (format nil "program ~d does not compile: ~a"
                    (job-number job)
                    (uiop:read-file-string (uiop:subpathname (job-folder job) "messages.txt"))))))

(defun run-batch (setting folder numbers)
  "Builds a few programs side by side."
  (let ((jobs (mapcar (lambda (number) (prepare-job setting folder number)) numbers)))
    (dolist (job jobs)
      (start-build setting job))

    (loop for job in jobs
          append (finish-job setting job))))

(defun run-all (setting folder count)
  (loop for start from 0 below count by *jobs*
        append (run-batch setting
                          folder
                          (loop for number from start below (min count (+ start *jobs*))
                                collect number))))

(defun make-work-folder (setting)
  (uiop:subpathname (uiop:temporary-directory)
                    (format nil "ves_division_~a_~d/"
                            (setting-target setting)
                            (setting-seed setting))))

(defun print-wrong (wrong)
  (loop for line in wrong
        repeat 20
        do (format t "~a~%" line)))

(defun main ()
  (let* ((setting (read-setting))
         (count (parse-integer (or (first (uiop:command-line-arguments)) "12")))
         (folder (make-work-folder setting))
         (wrong (unwind-protect (run-all setting folder count)
                  (uiop:delete-directory-tree folder :validate t :if-does-not-exist :ignore))))
    (print-wrong wrong)
    (format t "seed ~d: ~d divisors on ~a, ~d wrong~%"
            (setting-seed setting)
            (* count *divisions-in-a-program*)
            (setting-target setting)
            (length wrong))
    (uiop:quit (if wrong 1 0))))

(main)
