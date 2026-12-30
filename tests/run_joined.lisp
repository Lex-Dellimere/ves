;;;; Joins two simulated Pico 2 boards by their serial ports and counts the messages of the link.

;; The line damages one byte in 60 and loses one in 90, and every message must arrive once and in
;; order. The words are seeds. VES is the compiler.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-joined
  (:use :cl :ves-base :ves-tests))

(in-package :run-joined)

(defparameter *wanted* "sent 60 got 60 wrong 0 lost 0")

(defun build-board (compiler work board)
  "NIL, or the first lines of what the compiler says."
  (let ((built (run-program (list compiler "build" (join-path work board)) :join-errors t)))
    (unless (has-succeeded built)
      (format nil "FAIL board ~A does not build~%~{~A~%~}"
              board
              (subseq (split-lines (outcome-output built))
                      0
                      (min 4 (length (split-lines (outcome-output built)))))))))

(defun join-boards (work seed)
  (run-program (call-simulator "joined_pico2.lisp"
                               (join-path work "one/build/program")
                               (join-path work "two/build/program")
                               "--milliseconds" "2000"
                               "--until" *wanted*
                               "--damage" "60"
                               "--drop" "90"
                               "--start" "35"
                               "--seed" seed)
               :join-errors t))

(defun judge-seed (work seed)
  "Whether both boards got all, and what to say."
  (let* ((joined (join-boards work seed))
         (arrivals (count-if (lambda (line) (contains *wanted* line))
                             (split-lines (outcome-output joined)))))
    (if (and (>= arrivals 2) (has-succeeded joined))
        (list t (format nil "ok seed ~A~%" seed))
        (list nil (format nil "FAIL seed ~A~%~A" seed (outcome-output joined))))))

(defun judge-seeds (work seeds)
  (prepare-simulator)

  (let ((results (run-jobs (lambda (seed) (judge-seed work seed)) seeds :jobs 2)))
    (dolist (result results)
      (write-string (second result)))

    (if (every #'first results) 0 1)))

(defun main (&key words)
  (with-work-folder (work)
    (let ((compiler (find-compiler)))
      (copy-folder (project-path "tests/joined") work)

      (let ((fault (or (build-board compiler work "one")
                       (build-board compiler work "two"))))
        (if fault
            (progn (write-string fault)
                   1)
            (judge-seeds work (or words '("1"))))))))

(run-driver #'main :about "Joins two simulated Pico 2 boards." :words "[seed ...]")
