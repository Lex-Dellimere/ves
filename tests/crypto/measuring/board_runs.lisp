;;;; Runs examples/crypto/pico2_measure in small on the simulated Pico 2.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :pico2-chip (merge-pathnames "../units/pico2_chip.lisp" *load-truename*))
(require :builds (merge-pathnames "../runs/builds.lisp" *load-truename*))
(require :noise-model (merge-pathnames "../units/rp2350_noise_model.lisp" *load-truename*))
(require :sha-model (merge-pathnames "../units/rp2350_sha_model.lisp" *load-truename*))

(defpackage :board-runs
  (:use :cl :builds :pico2-chip :rp2350-noise-model :rp2350-sha-model)
  (:import-from :ves-base #:project-path #:join-path #:copy-folder #:make-folder #:read-text
                #:write-text #:replace-once #:split-lines #:decode-text)
  (:export #:board-run #:board-run-resets #:board-run-lines #:board-run-given #:run-example))

(in-package :board-runs)

(defconstant +most-seconds+ 60)
(defconstant +opened-after+ 3/10)

(defstruct (board-run (:constructor make-board-run (resets lines given)))
  "lines is what the computer has read, and given holds the words of the noise unit."
  resets lines given)

(defparameter *small-amounts*
  '(("runs: u32 = 1000" "runs: u32 = 2")
    ("warm_ups: u32 = 3" "warm_ups: u32 = 1")
    ("groups: usize = 5462" "groups: usize = 30")
    ("starts: usize = 1000" "starts: usize = 3")
    ("checked: usize = 1000" "checked: usize = 8")))

(defparameter *one-work*
  '(("all_works: [Work; 5] = [Hash, ChaCha, Cipher, Exchange, Sign]"
     "all_works: [Work; 1] = [Hash]"))
  "The functions take most of the time, so they all run with one kind of reset only.")

(defun change-file (path changes)
  (write-text path (reduce (lambda (text change)
                             (replace-once text (first change) (second change)))
                           changes
                           :initial-value (read-text path))))

(defun build-example (resets has-all-works)
  "Gives the path of the program."
  (let ((folder (work-path "pico2_measure" (string-downcase resets))))
    (make-empty-folder folder)
    (copy-folder (project-path "examples/crypto/pico2_measure") folder
                 :except '("build" "judge" "judge.*" "*.uf2"))
    (make-folder (join-path folder "build"))
    (change-file (join-path folder "src/amounts.ves") *small-amounts*)

    (unless has-all-works
      (change-file (join-path folder "src/works.ves") *one-work*))

    (multiple-value-bind (program messages) (compile-folder folder)
      (or program
          (error "the program does not build:~%~A" messages)))))

(defun run-example (resets has-all-works)
  "resets is a kind of reset that the model of the noise unit knows."
  (let* ((board (load-board (build-example resets has-all-works)))
         (noise (attach-noise board :resets resets)))
    (attach-sha board)
    (limit-time board +most-seconds+)
    (open-cable board +opened-after+)
    (run-to-end board)

    (make-board-run resets
                    (split-lines (decode-text (read-printed board)))
                    (loop for group in (list-groups noise)
                          append (group-words group)))))

(provide :board-runs)
