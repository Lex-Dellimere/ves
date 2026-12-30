;;;; Random programs as projects in a folder: written, built and run on a platform.

(defpackage :random-projects
  (:use :cl :ves-base :random-platforms)
  (:import-from :code-size #:add-code-size)
  (:import-from :routines #:program-text #:program-head #:program-proof #:program-most-faults
                #:program-arguments #:program-answers-on-output #:program-shared-files
                #:program-window)
  (:export #:write-project #:build-project #:read-refusals #:build-for-refusals
           #:run-project #:run-built
           #:build-code #:build-words #:project-run-lines #:project-run-ending
           #:has-ended-well))

(in-package :random-projects)

(defparameter *seconds-of-a-build* 60)

(defparameter *seconds-of-a-run* 30)

(defparameter *shared-folder* (join-path (this-folder) ".." "shared"))

;; Among the shared files of a program, this one stands for its build file and is no module.
(defparameter *build-file* "build.ves")

(defstruct build
  "What stops a build: the code of the first error, or only words when the compiler itself fails."
  code
  words)

(defstruct project-run
  "The lines that the program logs, in which the word fault stands for each fault. The ending is NIL
for exit 0."
  lines
  ending
  fault-count
  most-faults)

(defun print-own-build-file (program platform)
  (format nil "~a~abuild: Project = Project {
    entry = \"src/main.ves\",
    ~a
    proof = ~a,
    faults = Restart { limit = ~d, within = ~a, then = Exit },
}
"
          (platform-regions platform) (program-head program) (platform-place platform)
          (program-proof program) (program-most-faults program)
          (or (program-window program) "1s")))

(defun print-shared-build-file (program platform)
  "The build file of tests/programs/shared, with the target, proof and fault limit of the program."
  (let* ((text (read-text (join-path *shared-folder* *build-file*)))
         (targeted (replace-once text "target = LinuxX86_64," (platform-place platform)))
         (proven (replace-once targeted
                               "proof = Flow"
                               (format nil "proof = ~a" (program-proof program))))
         (limited (replace-once proven
                                "limit = 0, within = 1s"
                                (format nil "limit = ~d, within = ~a"
                                        (program-most-faults program)
                                        (or (program-window program) "1000s")))))
    (concatenate 'string (platform-regions platform) (program-head program) limited)))

(defun has-shared-build-file (program)
  (member *build-file* (program-shared-files program) :test #'string=))

(defun print-build-file (program platform)
  (if (has-shared-build-file program)
      (print-shared-build-file program platform)
      (print-own-build-file program platform)))

(defun list-modules (program)
  (remove *build-file* (program-shared-files program) :test #'string=))

(defun print-source (program platform)
  (replace-text (program-text program) "Linux::exit(0)" (platform-exit-call platform)))

(defun write-project (folder program platform)
  (write-text (join-path folder *build-file*)
              (add-code-size (print-build-file program platform)))
  (write-text (join-path folder "src" "main.ves") (print-source program platform))

  (dolist (name (list-modules program))
    (copy-file (join-path *shared-folder* name) (join-path folder "src" name))))

(defun program-path (folder)
  (join-path folder "build" "program"))

(defun is-error (message)
  (string= (message-kind message) "error"))

(defun is-compiler-fault (message)
  "A code from V9000 on is a fault of the compiler itself."
  (starts-with "V9" (message-code message)))

(defun cut-words (text)
  "The start of what a program says, without the end of its line."
  (string-trim '(#\Newline #\Return) (cut-text text 150)))

(defun describe-ending (outcome)
  (cond
    ((outcome-timed-out outcome) "its time ran out")
    ((outcome-signal outcome) (format nil "signal ~d" (outcome-signal outcome)))
    (t (format nil "exit ~d" (outcome-code outcome)))))

(defun describe-failed-build (outcome printed code)
  (make-build :code code
              :words (format nil "~a, ~a" (describe-ending outcome) (cut-words printed))))

(defun remove-program (folder)
  "A folder may hold the program of an earlier build."
  (when (is-file (program-path folder))
    (delete-path (program-path folder))))

(defun build-project (compiler folder)
  "NIL when the program is there, or a build that says what stopped it."
  (remove-program folder)

  (let* ((outcome (run-program (list compiler folder) :seconds *seconds-of-a-build*))
         (message (find-if #'is-error (read-messages (outcome-errors outcome)))))
    (unless (and (has-succeeded outcome) (is-file (program-path folder)))
      (describe-failed-build outcome
                             (outcome-errors outcome)
                             (when (and message (not (is-compiler-fault message)))
                               (message-code message))))))

(defun find-source-line (place)
  "The line of a place in src/main.ves, or NIL."
  (let* ((name "src/main.ves:")
         (start (and place (search name place))))
    (when (and start (or (zerop start) (char= (char place (1- start)) #\/)))
      (parse-integer place :start (+ start (length name)) :junk-allowed t))))

(defun list-refusals (messages)
  "Each error in src/main.ves as a cons of its line and its code."
  (loop for message in messages
        for line = (find-source-line (message-place message))
        when (and line (is-error message))
          collect (cons line (message-code message))))

(defun has-compiler-failed (outcome messages)
  "A compiler that refuses ends with 1."
  (or (outcome-timed-out outcome)
      (not (member (outcome-code outcome) '(0 1)))
      (some (lambda (message)
              (and (is-error message) (is-compiler-fault message)))
            messages)))

(defun read-refusals (words)
  "Runs the compiler with these words. Gives what it refuses in src/main.ves, and as a second value
a build that says how the compiler failed, or NIL."
  (let* ((outcome (run-program words :seconds *seconds-of-a-build* :join-errors t))
         (printed (outcome-output outcome))
         (messages (read-messages printed)))
    (values (list-refusals messages)
            (when (has-compiler-failed outcome messages)
              (describe-failed-build outcome printed nil)))))

(defun build-for-refusals (compiler folder)
  "Builds the project. Says whether the program is there, what was refused and, as a third value,
a build that says how the compiler failed, or NIL."
  (remove-program folder)

  (multiple-value-bind (refusals failure) (read-refusals (list compiler folder))
    (values (is-file (program-path folder)) refusals failure)))

(defun run-built (folder platform words)
  "Runs the program that was built, with these words behind it."
  (run-program (append (platform-runner platform) (list (program-path folder)) words)
               :seconds *seconds-of-a-run*))

(defun read-log (text)
  (loop for whole-line in (split-lines text)
        for line = (string-right-trim '(#\Return) whole-line)
        unless (or (string= line "") (starts-with "qemu" line))
          collect (if (starts-with "fault[" line) "fault" line)))

(defun describe-run-ending (outcome platform)
  "NIL for exit 0. A board leaves the error output to QEMU, so that belongs to the ending."
  (unless (has-succeeded outcome)
    (format nil "~a~@[, ~a~]"
            (describe-ending outcome)
            (when (platform-logs-to-output platform)
              (cut-words (outcome-errors outcome))))))

(defun read-answer (program platform outcome)
  "The lines to judge. A program that answers on its output logs nothing, so that what it logs
stands behind them."
  (let ((log (read-log (if (platform-logs-to-output platform)
                           (outcome-output outcome)
                           (outcome-errors outcome)))))
    (if (program-answers-on-output program)
        (append (split-lines (outcome-output outcome)) log)
        log)))

(defun run-project (folder program platform)
  (let* ((outcome (run-built folder
                             platform
                             (mapcar #'princ-to-string (program-arguments program))))
         (lines (read-answer program platform outcome)))
    (make-project-run :lines lines
                      :ending (describe-run-ending outcome platform)
                      :fault-count (count "fault" lines :test #'string=)
                      :most-faults (program-most-faults program))))

(defun has-ended-well (run)
  "A program may end with a code other than 0 only behind more faults than its project allows."
  (or (null (project-run-ending run))
      (and (starts-with "exit" (project-run-ending run))
           (> (project-run-fault-count run) (project-run-most-faults run)))))
