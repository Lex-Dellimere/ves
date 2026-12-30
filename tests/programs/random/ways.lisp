;;;; Tries what one seed gives in the way of its kind.

(defpackage :random-ways
  (:use :cl :ves-base :random-kinds :random-platforms :random-judging)
  (:import-from :random-projects #:write-project #:build-for-refusals #:run-built)
  (:export #:judge-seed #:describe-kind-verdicts #:list-kind-lines #:count-refusals
           #:is-hollow))

(in-package :random-ways)

;; How often a program is built with refused lines taken out before it counts as refused.
(defparameter *most-builds* 25)

(defstruct trial
  "One seed of a kind, with the compiler, the folder of its projects and a platform or NIL. The
flags are words for the kinds that judge themselves."
  kind
  seed
  compiler
  folder
  platform
  flags)

(defun call-generator (trial name &rest arguments)
  (apply #'call-kind (trial-kind trial) name arguments))

(defun write-seed-program (trial)
  (call-generator trial "WRITE-PROGRAM" (trial-seed trial)))

(defun find-platform (trial program)
  "Without a platform a program runs on the target of its own or of its kind."
  (or (trial-platform trial)
      (find-linux-platform
       (or (find-kind-target (trial-kind trial) program (trial-seed trial))
           "LinuxX86_64"))))

(defun try-program (trial program)
  (judge-program (trial-compiler trial)
                 (trial-folder trial)
                 program
                 (find-platform trial program)))

(defun try-refusals (trial program words)
  (judge-refusals words (trial-folder trial) program (find-platform trial program)))

(defun try-by-run (trial)
  (try-program trial (write-seed-program trial)))

(defun try-by-build (trial)
  "The program is only built, with the word behind the folder that asks for every message."
  (try-refusals trial
                (write-seed-program trial)
                (list (trial-compiler trial) (trial-folder trial) "all")))

(defun try-by-check (trial)
  "The program is checked, and what the check accepts is then run."
  (multiple-value-bind (verdict refusals)
      (try-refusals trial
                    (write-seed-program trial)
                    (list (trial-compiler trial) "check" (trial-folder trial) "all"))
    (if (eq (verdict-kind verdict) :right)
        (try-program trial
                     (call-generator trial "WRITE-ACCEPTED-PROGRAM" (trial-seed trial) refusals))
        verdict)))

(defun judge-complaints (complaints platform)
  "One verdict on all the questions whose refusal is wrong."
  (if complaints
      (make-verdict :kind :wrong :detail (join-texts complaints "; ") :platform platform)
      (make-verdict :kind :right)))

(defun try-by-questions (trial)
  "Stops at the first program that is broken or builds what it should not. A refused program is
judged by its question."
  (let ((complaints '())
        (platform nil))
    (dolist (question (call-generator trial "WRITE-QUESTIONS" (trial-seed trial)))
      (let ((verdict (try-program trial (call-generator trial "QUESTION-PROGRAM" question))))
        (setf platform (verdict-platform verdict))

        (case (verdict-kind verdict)
          (:right)
          (:refused
           (let ((complaint (call-generator trial
                                            "JUDGE-REFUSAL"
                                            question
                                            (verdict-detail verdict))))
             (when complaint
               (push complaint complaints))))
          (t
           (return-from try-by-questions verdict)))))

    (judge-complaints (reverse complaints) platform)))

(defun try-by-own-judge (trial judge-in-folder)
  "A judge that builds and runs the program in its own way. Without a platform it runs on 64 bit
Linux of this machine, and a refused program is named by its code alone."
  (let* ((platform (or (trial-platform trial)
                       (find-linux-platform "LinuxX86_64")))
         (verdict (funcall judge-in-folder
                           (trial-seed trial)
                           (trial-folder trial)
                           (trial-compiler trial)
                           platform)))
    (setf (verdict-platform verdict) (platform-name platform))

    (when (eq (verdict-kind verdict) :refused)
      (setf (verdict-detail verdict) (first (split-words (verdict-detail verdict)))))

    verdict))

(defun build-without-refused (trial judge platform)
  "Builds, takes out what is refused and builds again. Gives whether the program is there, what was
refused last and how the compiler failed, if it did."
  (loop for build from 1
        do (write-project (trial-folder trial)
                          (call-generator trial "PRINT-JUDGED" judge)
                          platform)
           (multiple-value-bind (is-built refusals failure)
               (build-for-refusals (trial-compiler trial) (trial-folder trial))
             (when (or is-built
                       failure
                       (not (call-generator trial "TAKE-OUT-REFUSED" judge refusals))
                       (= build *most-builds*))
               (return (values is-built refusals failure))))))

(defun run-calls (trial judge platform)
  (loop for words in (call-generator trial "LIST-CALL-WORDS" judge)
        for index from 0
        do (call-generator trial "JUDGE-CALL"
                           judge
                           index
                           (run-built (trial-folder trial) platform words))))

(defun try-by-taking-out (trial)
  "Takes out the lines that are refused until the program is built, then runs each of its calls."
  (let* ((judge (call-generator trial "START-JUDGE" (trial-seed trial)))
         (platform (find-platform trial (call-generator trial "PRINT-JUDGED" judge))))
    (multiple-value-bind (is-built refusals failure) (build-without-refused trial judge platform)
      (when is-built
        (run-calls trial judge platform))

      (judge-taken-out (call-generator trial "FIND-COMPLAINT" judge)
                       (call-generator trial "SUMMARIZE-FINDINGS" judge)
                       is-built
                       refusals
                       failure
                       platform))))

(defun try-by-itself (trial)
  "The kind builds and runs in its own way, and notes what its summary counts."
  (multiple-value-bind (verdict-kind detail note)
      (apply #'call-generator
             trial
             "JUDGE-IN-FOLDER"
             (trial-compiler trial)
             (trial-folder trial)
             (trial-seed trial)
             (trial-flags trial))
    (make-verdict :kind verdict-kind :detail detail :note note)))

(defun try-seed (trial)
  (ecase (kind-way (trial-kind trial))
    (:run (try-by-run trial))
    (:build (try-by-build trial))
    (:check-then-run (try-by-check trial))
    (:questions (try-by-questions trial))
    ;; The program is built once and runs once for each set of arguments.
    (:argument-runs (try-by-own-judge trial #'expressions-judging:judge-in-folder))
    (:memory-runs (try-by-own-judge trial #'memory-judging:judge-in-folder))
    ;; A valid program and changed forms of it, each built and run.
    (:changed-forms (try-by-own-judge trial #'linear-judging:judge-in-folder))
    ;; The program is built until only claims remain that the compiler proves, which then hold.
    (:claims (try-by-own-judge trial #'proofs-judging:judge-in-folder))
    (:take-out (try-by-taking-out trial))
    ;; The program is built once and runs once for each of its numbers.
    (:number-runs (try-by-own-judge trial #'changes-judging:judge-in-folder))
    (:judges-itself (try-by-itself trial))))

(defun describe-kind-verdicts (kind verdicts)
  "What the way of the kind adds to the line that sums up its verdicts, or NIL."
  (case (kind-way kind)
    (:claims (proofs-judging:describe-verdicts verdicts))
    (:changed-forms (linear-judging:describe-verdicts verdicts))))

(defun list-notes (verdicts)
  "A cons of each verdict's kind and its note."
  (mapcar (lambda (verdict)
            (cons (verdict-kind verdict) (verdict-note verdict)))
          verdicts))

(defun list-kind-lines (kind verdicts)
  "The lines that a kind which judges itself prints before the line that sums up its verdicts."
  (when (eq (kind-way kind) :judges-itself)
    (call-kind kind "SUMMARIZE" (list-notes verdicts))))

(defun is-hollow (kind verdicts)
  "Whether a kind that judges itself says that its verdicts prove too little."
  (and (eq (kind-way kind) :judges-itself)
       (has-kind-function kind "IS-HOLLOW")
       (call-kind kind "IS-HOLLOW" (list-notes verdicts))))

(defun count-refusals (kind verdicts)
  "How many were refused and out of how many: programs, or for linear their changed forms."
  (if (eq (kind-way kind) :changed-forms)
      (linear-judging:count-refusals verdicts)
      (values (count :refused verdicts :key #'verdict-kind)
              (length verdicts))))

(defun is-worth-keeping (kind verdict)
  "A refused program of a kind with a judge of its own is looked at too."
  (member (verdict-kind verdict)
          (if (member (kind-way kind)
                      '(:argument-runs :memory-runs :changed-forms :number-runs :judges-itself))
              '(:wrong :broken :refused)
              '(:false :wrong :broken))))

(defun keep-project (folder keep kind verdict)
  "Puts a project that went wrong where it can be looked at."
  (let ((kept (join-path keep (format nil "~a_~(~a~)_~d"
                                      (kind-name kind)
                                      (verdict-kind verdict)
                                      (verdict-seed verdict)))))
    (make-folder kept)
    (copy-folder folder kept)))

(defun judge-seed (kind seed &key compiler platform keep flags)
  "The verdict on one seed."
  (with-work-folder (folder)
    (let ((verdict (try-seed (make-trial :kind kind
                                         :seed seed
                                         :compiler compiler
                                         :folder folder
                                         :platform platform
                                         :flags flags))))
      (setf (verdict-seed verdict) seed)

      (when (and keep (is-worth-keeping kind verdict))
        (keep-project folder keep kind verdict))

      (when (member (verdict-kind verdict) '(:false :wrong :broken))
        (setf (verdict-detail verdict)
              (format nil "~@[~a, ~]~a" (verdict-platform verdict) (verdict-detail verdict))))

      verdict)))
