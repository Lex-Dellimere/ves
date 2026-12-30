;;;; Runs programs in QEMU that interrupts cut at any instruction, or at the deepest one.

;; run_interrupts.lisp [programs|records|reactions|depths] ..., none means all four. programs runs
;; random programs inside a slow interrupt, records sends them between reactors, reactions lets the
;; reactions of one reactor stand at several levels, and depths compares the stack of a run with
;; the figure of ves report. VES is the compiler.

(load (merge-pathnames "programs/random/load.lisp" *load-truename*))
(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/json")

(ves-loader:load-parts "interrupts/boards" "interrupts/running" "interrupts/trials"
                       "interrupts/budget" "interrupts/urgent" "interrupts/programs"
                       "interrupts/links" "interrupts/record_programs" "interrupts/records"
                       "interrupts/reactors" "interrupts/reactor_programs"
                       "interrupts/reactions" "interrupts/depth_programs"
                       "interrupts/stack_depth" "interrupts/depths")

(defpackage :run-interrupts
  (:use :cl :ves-base :interrupts-boards :interrupts-trials)
  (:import-from :interrupts-programs #:*programs-suite*)
  (:import-from :interrupts-records #:*records-suite*)
  (:import-from :interrupts-reactions #:*reactions-suite*)
  (:import-from :interrupts-depths #:*depths-suite*))

(in-package :run-interrupts)

(defparameter *suites*
  (list *programs-suite* *records-suite* *reactions-suite* *depths-suite*))

(defun find-suite (name)
  (or (find name *suites* :key #'suite-name :test #'string=)
      (error "there is no test ~a. The tests are~{ ~a~}" name (mapcar #'suite-name *suites*))))

(defun choose-suites (names)
  (if names
      (mapcar #'find-suite names)
      *suites*))

(defun find-exit-code (outcomes)
  "1 when something is wrong, or when no test could run."
  (if (or (member :wrong outcomes) (not (member :right outcomes)))
      1
      0))

(defun main (&key words first count minutes keep board)
  (let* ((suites (choose-suites words))
         (compiler (find-compiler))
         (boards (if board (list (find-board board)) *boards*))
         (outcomes (loop for suite in suites
                         collect (run-suite suite
                                            :first first
                                            :count count
                                            :minutes minutes
                                            :keep keep
                                            :compiler compiler
                                            :boards boards))))
    (find-exit-code outcomes)))

(run-driver #'main
            :about "Interrupts programs in QEMU. VES names the compiler."
            :words "[programs|records|reactions|depths] ..., else all four"
            :options `(("--first SEED" :whole 1 "the first seed")
                       ("--count COUNT" :whole nil
                        "seeds, else 2 of each kind for programs, 120 for records and 30 else")
                       ("--minutes N" :number 0 "after that no program starts")
                       ("--keep FOLDER" :text nil "where wrong programs go")
                       ("--board NAME" ,(mapcar #'board-name *boards*) nil
                        "the only board to take")))
