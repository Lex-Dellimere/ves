;;;; Runs each function with two keys and compares what is left at a check that fails, and when the
;;;; program asks the system to end it.

(defpackage :residue
  (:use :cl :ves-base :ves-base/patterns :remote-core :user-core :secret-projects :secret-linux
        :rests)
  (:export #:test-residue))

(in-package :residue)

(defparameter *most-tries* 20)

(defstruct group
  "A program with several works. The first look is at the last of so many faults, and the second at
the end, if it ends. A program that may restart reads the clock, so it runs twice with the first
key, and what differs then does not count. While a function that holds the key still runs, registers
do not count. On a carved stack the main stack holds public numbers of the key, so only the static
memory counts. That may hold the key itself, which is so many bytes."
  name
  (faults 1)
  (ends t)
  may-restart
  only-with-carved-stacks
  registers-count
  stack-counts
  key-bytes)

(defparameter *groups*
  (list (make-group :name "kinds" :registers-count t :stack-counts t)
        (make-group :name "loops" :registers-count t :stack-counts t)
        (make-group :name "copied" :registers-count t :stack-counts t)
        (make-group :name "ended" :faults 0 :may-restart t :registers-count t :stack-counts t)
        (make-group :name "restart" :faults 2 :ends nil :may-restart t :stack-counts t)
        (make-group :name "endless" :registers-count t :stack-counts t)
        (make-group :name "deeper" :registers-count t :stack-counts t)
        (make-group :name "moved" :stack-counts t :key-bytes 136)
        (make-group :name "carved" :only-with-carved-stacks t :registers-count t :stack-counts t
                    :key-bytes 0)
        (make-group :name "carved_fault" :faults 2 :ends nil :may-restart t
                    :only-with-carved-stacks t :key-bytes 0)))

(defparameter *targets-with-carved-stacks* '("LinuxX86_64" "LinuxThumb"))

(defstruct work
  "One function of a group on a target, called by the number that the program gets. The segments are
the memory that the program may write."
  group
  target
  program
  segments
  number
  name)

(defstruct stop
  "The name says where the program stood."
  name
  rest)

(defun group-path (group)
  (join-path "programs" (group-name group) "src" "main.ves"))

(defun list-functions (group)
  "Pairs of a number and a name. A program without a function run does a single work."
  (let* ((source (read-text (join-path *secrets-folder* (group-path group))))
         (place (search (format nil "~%run(") source)))
    (if place
        (loop for (nil number call) in (find-matches "(?m)^        (\\d+) -> (.*)$"
                                                     (subseq source place))
              collect (cons (parse-integer number)
                            (replace-matches "\\(.*" (replace-matches "^.* = " call "") "")))
        (list (cons 1 (group-name group))))))

(defun build-group (compiler folder group target)
  (let ((built (build-source-file compiler
                                  folder
                                  target
                                  (group-path group)
                                  :restarts (if (group-may-restart group) 3 0))))
    (or (built-program built)
        (error "~a does not build for ~a: ~a"
               (group-name group) target (cut-text (built-messages built) 400)))))

(defun list-pairs ()
  "Every group with every target that can run it."
  (loop for target in *target-names*
        append (loop for group in *groups*
                     when (or (not (group-only-with-carved-stacks group))
                              (member target *targets-with-carved-stacks* :test #'string=))
                       collect (list group target))))

(defun list-works (compiler folder group target)
  (loop with program = (build-group compiler folder group target)
        with segments = (list-written-segments program)
        for (number . name) in (list-functions group)
        collect (make-work :group group
                           :target target
                           :program program
                           :segments segments
                           :number number
                           :name name)))

(defun build-works (compiler folder)
  (loop for works in (run-jobs (lambda (pair)
                                 (destructuring-bind (group target) pair
                                   (list-works compiler
                                               (join-path folder
                                                          (format nil "~a.~a"
                                                                  (group-name group) target))
                                               group
                                               target)))
                               (list-pairs))
        append works))

(defun look-at (core work name)
  (make-stop :name name
             :rest (read-rest core (work-target work) (work-segments work))))

(defun stop-at-fault (core work faults)
  (run-to core (find-function (work-program work) "report_fault") faults)
  (look-at core work "at the fault"))

(defun stop-at-exit (core work)
  (run-to-exit core (work-target work))
  (look-at core work "at the exit"))

(defun run-work (work key)
  "The stops of one run."
  (let ((group (work-group work)))
    (with-user-core (core (work-target work) (work-program work)
                     :words (list (format nil "~d" (work-number work)))
                     :input key)
      (append (when (plusp (group-faults group))
                (list (stop-at-fault core work (group-faults group))))
              (when (group-ends group)
                (list (stop-at-exit core work)))))))

(defun compare-rests (group one two)
  "Texts for all that differs and counts."
  (append (when (group-registers-count group)
            (list-different-registers one two))
          (when (group-stack-counts group)
            (list-different-pages one two))
          (when (group-key-bytes group)
            (list-different-statics one two (group-key-bytes group)))))

(defun compare-runs (group stops other-stops)
  (loop for stop in stops
        for other-stop in other-stops
        append (loop for difference in (compare-rests group (stop-rest stop) (stop-rest other-stop))
                     collect (format nil "~a ~a" difference (stop-name stop)))))

(defun have-same-pointer (stops other-stops)
  (= (rest-of-run-pointer (stop-rest (first stops)))
     (rest-of-run-pointer (stop-rest (first other-stops)))))

(defun run-with-both-keys (work)
  "The stops of two runs with the same stack pointer. For a target with 64 bits QEMU puts the stack
at one of a few places."
  (loop repeat *most-tries*
        for (stops other-stops) = (loop for key in (list-keys)
                                        collect (run-work work key))
        when (have-same-pointer stops other-stops)
          return (values stops other-stops)
        finally (error "no two runs end with the same stack pointer")))

(defun find-noise (work stops)
  "What differs in one more run with the first key."
  (when (group-may-restart (work-group work))
    (loop repeat *most-tries*
          for other-stops = (run-work work (first (list-keys)))
          when (have-same-pointer stops other-stops)
            return (compare-runs (work-group work) stops other-stops)
          finally (error "no other run ends with the same stack pointer"))))

(defun judge-work (work)
  "NIL when the work leaves nothing that was made from the key."
  (multiple-value-bind (stops other-stops) (run-with-both-keys work)
    (let ((finds (set-difference (compare-runs (work-group work) stops other-stops)
                                 (find-noise work stops)
                                 :test #'string=)))
      (when finds
        (format nil "~a ~a on ~a leaves ~{~a~^, ~}"
                (group-name (work-group work))
                (work-name work)
                (work-target work)
                (subseq finds 0 (min 6 (length finds))))))))

(defun test-residue (compiler)
  (with-work-folder (folder)
    (let ((complaints (run-jobs #'judge-work (build-works compiler folder))))
      (values (length complaints) (remove nil complaints)))))
