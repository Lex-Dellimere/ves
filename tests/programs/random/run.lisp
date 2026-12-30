;;;; Builds and runs random programs of some kinds and compares what they log with their models.

(load (merge-pathnames "load.lisp" *load-truename*))

(defpackage :random-programs
  (:use :cl :ves-base :random-kinds :random-platforms :random-judging :random-ways)
  (:import-from :routines #:program #:program-text #:program-wanted)
  (:import-from :numbers-model #:set-address-bits))

(in-package :random-programs)

(defparameter *board-names* '("FeatherF405")
  "Targets that only kinds which judge themselves run on.")

(defun count-verdicts (verdicts verdict-kind)
  (count verdict-kind verdicts :key #'verdict-kind))

(defun list-codes (verdicts)
  "The codes of the refused programs with their counts, such as (V0501 12)."
  (let ((codes (loop for verdict in verdicts
                     when (eq (verdict-kind verdict) :refused)
                       collect (verdict-detail verdict))))
    (loop for code in (sort (remove-duplicates codes :test #'string=) #'string<)
          collect (list code (count code codes :test #'string=)))))

(defun print-problems (kind verdicts)
  (dolist (verdict verdicts)
    (when (member (verdict-kind verdict) '(:false :wrong :broken))
      (print-line "FAIL ~a ~d ~(~a~): ~a"
                  (kind-name kind)
                  (verdict-seed verdict)
                  (verdict-kind verdict)
                  (verdict-detail verdict)))))

(defun find-count (verdicts verdict-kind)
  "The count of the verdicts of this kind, or NIL when there are none."
  (let ((count (count-verdicts verdicts verdict-kind)))
    (when (plusp count)
      count)))

(defun print-summary (kind verdicts)
  (dolist (line (list-kind-lines kind verdicts))
    (print-line "~a" line))

  (print-line "~a: ~d of ~d programs say what the model says~@[, ~d refused~]~:{, ~a ~d times~}~
               ~@[, ~d refused as they have to be~]~@[, ~d skipped~]~@[, ~a~]"
              (kind-name kind)
              (count-verdicts verdicts :right)
              (length verdicts)
              (find-count verdicts :refused)
              (list-codes verdicts)
              (find-count verdicts :known)
              (find-count verdicts :skipped)
              (describe-kind-verdicts kind verdicts)))

(defparameter *spare-refusals* 3
  "A short run may have so many more than the share of its kind.")

(defun has-few-refusals (kind verdicts)
  (multiple-value-bind (count total) (count-refusals kind verdicts)
    (let ((share (kind-most-refused kind)))
      (or (zerop count)
          (and (plusp share)
               (<= count (+ *spare-refusals* (* share total))))))))

(defun is-clean (kind verdicts)
  "Whether something was tried, nothing failed, few enough programs were refused and the kind
finds that its verdicts prove enough."
  (and (plusp (count-verdicts verdicts :right))
       (zerop (count-verdicts verdicts :false))
       (zerop (count-verdicts verdicts :wrong))
       (zerop (count-verdicts verdicts :broken))
       (has-few-refusals kind verdicts)
       (not (is-hollow kind verdicts))))

(defun run-kind (kind seeds minutes jobs judge-options)
  "Tries the seeds and says whether the kind is clean."
  (let ((verdicts (run-jobs (lambda (seed)
                              (apply #'judge-seed kind seed judge-options))
                            seeds
                            :jobs jobs
                            :minutes minutes
                            :on-fault (lambda (seed fault)
                                        (make-verdict :seed seed
                                                      :kind :broken
                                                      :detail (describe-fault fault))))))
    (print-problems kind verdicts)
    (print-summary kind verdicts)

    (is-clean kind verdicts)))

(defun choose-kinds (names is-watched)
  "The named kinds, else all that run where the programs are to run."
  (cond
    (names (mapcar #'find-kind names))
    (is-watched (remove-if #'kind-needs-linux (list-kinds)))
    (t (list-kinds))))

(defun choose-compiler (kind judge-options folder)
  "The options with the compiler that the kind needs."
  (let ((compiler (getf judge-options :compiler)))
    (list* :compiler (prepare-kind-compiler kind compiler folder) judge-options)))

(defun run-kinds (kinds seeds minutes jobs judge-options folder)
  "Runs all kinds and gives the exit code."
  (let ((failed-kinds (loop for kind in kinds
                            unless (run-kind kind
                                             seeds
                                             minutes
                                             jobs
                                             (choose-compiler kind judge-options folder))
                              collect (kind-name kind))))
    (when failed-kinds
      (print-line "something is wrong in~{ ~a~}" failed-kinds))

    (if failed-kinds 1 0)))

(defun is-board-name (target)
  (member target *board-names* :test #'equal))

(defun choose-platform (target watched folder)
  "NIL when each program runs on the target of its own."
  (cond
    (watched (find-watched-board (parse-integer watched) (build-watcher folder)))
    ((and target (not (is-board-name target))) (find-linux-platform target))))

(defun check-target (kinds target)
  (when (and (is-board-name target)
             (notevery (lambda (kind) (eq (kind-way kind) :judges-itself)) kinds))
    (error "only a kind that judges itself runs on ~a" target)))

(defun set-target-width (target watched)
  "The generators give usize and isize the width of where the programs run."
  (cond
    (watched (set-address-bits (parse-integer watched)))
    (target (set-address-bits (if (search "64" target) 64 32)))))

(defun reduce-seed (kind seed compiler platform keep flags)
  "Cuts the failing program of the seed down, and gives the exit code. The flags go to a kind that
judges itself."
  (let ((cut-down (or (find-kind-reducer kind)
                      (error "the kind ~a has no reducer" (kind-name kind)))))
    (apply cut-down
           seed
           :compiler compiler
           :platform (or platform (find-linux-platform "LinuxX86_64"))
           :keep keep
           (when (eq (kind-way kind) :judges-itself)
             flags))))

(defun reduce-seeds (kinds seeds compiler platform keep flags)
  "Cuts the failing programs of the seeds down, and gives the largest exit code."
  (loop for kind in kinds
        maximize (loop for seed in seeds
                       maximize (reduce-seed kind seed compiler platform keep flags))))

(defun find-one-kind (names)
  (unless (= (length names) 1)
    (error "name the one kind"))

  (find-kind (first names)))

(defun show-program (kind seed flags)
  "Prints the program of a seed and what its model says. Gives 0."
  (let* ((words (loop for name in '(:plain :target)
                      when (getf flags name)
                        append (list name (getf flags name))))
         (made (apply #'call-kind kind "WRITE-PROGRAM" seed words)))
    (unless (typep made 'program)
      (error "the kind ~a does not show its programs" (kind-name kind)))

    (format t "~a~%~{~a~%~}" (program-text made) (program-wanted made))

    0))

(defun print-kind-stats (kind seeds plain)
  "Says what the programs of the seeds reach in the model of the kind. Gives 0."
  (call-kind kind "PRINT-STATS" seeds :plain plain)

  0)

(defun check-planted-mistakes (kind jobs flags)
  "Gives the count of the planted mistakes that the kind misses."
  (apply #'call-kind kind "CHECK-PLANTED" (find-compiler) :jobs jobs flags))

(defun run-or-reduce (words &key seeds minutes jobs target watched keep reduce flags)
  "Runs the kinds over the seeds, or cuts down the seeds to reduce."
  (with-work-folder (folder)
    (let ((kinds (choose-kinds words watched))
          (platform (choose-platform target watched folder))
          (compiler (find-compiler)))
      (check-target kinds target)

      (if reduce
          (reduce-seeds kinds (mapcar #'parse-integer reduce) compiler platform keep flags)
          (run-kinds kinds
                     seeds
                     minutes
                     jobs
                     (list :compiler compiler :platform platform :keep keep :flags flags)
                     folder)))))

(defun main (&key words first count minutes jobs target watched keep size reduce show stats
                  planted full plain still lanes seconds shift rows plant)
  (setf expressions:*size* (exact-numbers:round-to-double size))
  (set-target-width target watched)

  (let ((flags (list :full full :plain plain :still still :lanes lanes :seconds seconds
                     :shift shift :rows rows :plant plant :target target))
        (seeds (loop for seed from first below (+ first count)
                     collect seed)))
    (cond
      (show (show-program (find-one-kind words) show flags))
      (stats (print-kind-stats (find-one-kind words) seeds plain))
      (planted (check-planted-mistakes (find-one-kind words) jobs flags))
      (t (run-or-reduce words
                        :seeds seeds
                        :minutes minutes
                        :jobs jobs
                        :target target
                        :watched watched
                        :keep keep
                        :reduce reduce
                        :flags flags)))))

(run-driver #'main
            :about "Compares random programs with their models. VES names the compiler."
            :words "[name of a kind] ..., else all kinds"
            :options `(("--first SEED" :whole 1 "the first seed")
                       ("--count N" :whole 200 "how many programs of each kind")
                       ("--minutes N" :number 0 "after this time a kind starts no program")
                       ("--jobs N" :whole nil "how many run at a time")
                       ("--target NAME" ,(append *linux-names* *board-names*) nil
                        "where all programs run, or the board of lanes")
                       ("--watched BITS" ("32" "64") nil
                        "run on a board of QEMU that ends at an access that is not lined up")
                       ("--keep FOLDER" :text nil "where programs go that fail")
                       ("--size N" :number 1 "how long programs of expressions and proofs are")
                       ("--reduce SEED" :texts nil "cut down, for the kinds that have a reducer")
                       ("--show SEED" :whole nil "print the program of a seed of one kind")
                       ("--stats" :flag nil "say what the programs of levels reach")
                       ("--full" :flag nil "only programs of levels that meet a full ring")
                       ("--plain" :flag nil
                        "programs of levels for the plain tick, of deadlines with timers alone")
                       ("--still" :flag nil "do not run the programs of loops")
                       ("--planted" :flag nil "put mistakes into the compiler for lanes to find")
                       ("--lanes N" :texts nil "only this size of lanes, on x86-64")
                       ("--seconds N" :whole 2 "how long a program of deadlines runs, 0 for no run")
                       ("--shift N" :whole 3 "QEMU takes 2^N ns for each instruction of deadlines")
                       ("--rows" :flag nil "print each measured deadline")
                       ("--plant NAME" ("short" "clock" "idle" "hold" "late" "entry" "trigger") nil
                        "the part that deadline_model leaves out of the rule")))
