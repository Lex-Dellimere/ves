;;;; Links C archives into programs, compares them with calls from C, and hands over broken ones.

;; VES=<compiler> TARGET=LinuxX86_64, LinuxThumb or LinuxCortexM0 run_archives.lisp [name filter]
;; WITH=clang builds the archives with clang in place of gcc. ROOM names the folder for the work,
;; and KEEP keeps what was made.
;; run_archives.lisp random:COUNT:SEED    calls functions of random types
;; run_archives.lisp names:COUNT:SEED     shares names between members, strong, weak and common
;; run_archives.lisp spoiled:COUNT:SEED   changes bytes of an archive at random

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(defpackage :ves-archives
  (:use :cl :ves-base))

(in-package :ves-archives)

(defparameter *home* (this-folder))

(ves-loader:load-parts "checks/target" "checks/projects" "checks/good_cases" "checks/toolchain"
                       "checks/board" "checks/memory" "checks/beside_c" "checks/named"
                       "checks/right_programs" "checks/archive_bytes" "checks/broken"
                       "checks/types" "checks/random_calls" "checks/shared_names"
                       "checks/spoiled")

(defun read-counts (mode)
  "The two numbers of a mode such as random:4:7."
  (destructuring-bind (name count seed) (split-text mode ":")
    (declare (ignore name))

    (values (parse-integer count) (parse-integer seed))))

(defun run-fixed-checks ()
  (run-right-programs)

  (if (is-arm)
      (check-broken-on-arm)
      (check-broken-archives))

  (check-refused-types)
  (check-parts-of-types)
  (check-numbers-through-c)
  (check-names-in-c)

  (when (is-wanted "registers_beside_a_secret")
    (check-hidden-registers)))

(defun run-mode (mode)
  (multiple-value-bind (count seed)
      (if (find #\: mode)
          (read-counts mode)
          (values 0 0))
    (cond ((starts-with "random" mode) (run-random-calls count seed))
          ((starts-with "names" mode) (run-shared-names count seed))
          ((starts-with "spoiled" mode) (run-spoiled count seed))
          (t (run-fixed-checks)))))

(defun make-kept-folder (parent)
  "A folder with a name of its own that stays after the run."
  (let ((folder (join-path parent (format nil "archives_~D_~D"
                                          (get-universal-time) (sb-posix:getpid)))))
    (make-folder folder)

    folder))

(defun run-in-folder (mode)
  "Runs the checks in a folder of their own, which stays only with KEEP."
  (let ((parent (environment-text "ROOM" (project-path "build"))))
    (if (environment-text "KEEP")
        (let ((*work* (make-kept-folder parent)))
          (run-mode mode))
        (with-work-folder (folder :parent parent)
          (let ((*work* folder))
            (run-mode mode))))))

(defun main (&key words)
  (let* ((mode (if words
                   (first words)
                   ""))
         (*filter* mode)
         (*tally* (make-tally)))
    (run-in-folder mode)

    (let ((good (tally-good *tally*))
          (failed (tally-bad *tally*)))
      (print-line "~D ok, ~D failed" good failed)

      (if (and (plusp good) (zerop failed)) 0 1))))

(run-driver #'main
            :about "Links C archives with programs and compares them with the same calls from C."
            :words "[name filter | random:COUNT:SEED | names:COUNT:SEED | spoiled:COUNT:SEED]")
