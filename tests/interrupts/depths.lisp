;;;; The stack that a run needs beside the figure of ves report, with interrupts that come at the
;;;; deepest point of what they interrupt.

(defpackage :interrupts-depths
  (:use :cl :ves-base :ves-base/json :ves-base/patterns :ves-base/seeded-random
        :interrupts-boards :interrupts-running :interrupts-trials :interrupts-depth-programs
        :interrupts-stack-depth)
  (:export #:*depths-suite*))

(in-package :interrupts-depths)

(defparameter *idle-exceptions* 3
  "The tick of the clock, a fault of the core and an NMI, which don't come in the run.")

(defparameter *least-best-share* 9/10
  "A run whose programs all use less of their figures no longer tests the figure.")

(defparameter *least-programs-of-a-share* 10
  "Fewer programs may all stay far from their figures by chance.")

(defparameter *seconds-of-a-report* 60)

(defstruct depth
  "The bytes that a program uses, and those of its figure that the run can reach."
  used
  most)

(defun run-report (compiler folder words)
  (outcome-output (run-program (append (list compiler "report" folder) words)
                               :stack :unlimited
                               :seconds *seconds-of-a-report*)))

(defun read-figure (compiler folder)
  "The whole stack of the report, and whether it is proven."
  (let ((report (parse-json (run-report compiler folder (list "--json")))))
    (values (find-json report "stack" "whole")
            (equal (find-json report "stack" "label") "proven"))))

(defun find-number (pattern text)
  "The first group of the pattern as a number, or 0."
  (let ((found (find-match pattern text)))
    (if found
        (parse-integer (second found))
        0)))

(defun count-idle-bytes (compiler folder)
  "What the figure holds for the exceptions that don't come."
  (let* ((text (run-report compiler folder '()))
         (entry (find-number "with ([0-9]+) for the registers" text))
         (tick (find-number "([0-9]+) bytes for the tick of the clock" text)))
    (when (zerop entry)
      (error "the report names no bytes for the registers"))

    (+ tick (* *idle-exceptions* entry))))

(defun judge-built (compiler folder board)
  (multiple-value-bind (whole is-proven) (read-figure compiler folder)
    (let ((used (count-used-bytes board folder))
          (most (- whole (count-idle-bytes compiler folder))))
      (make-result :complaint (cond
                                ((> used most) (format nil "it uses ~d bytes of ~d" used most))
                                ((not is-proven) "the figure is not proven"))
                   :detail (make-depth :used used :most most)))))

(defun judge-depth (trial compiler folder)
  (destructuring-bind (board . levels) (trial-drawn trial)
    (let ((refusal (build-on-board compiler folder board (print-depth-program levels)
                                   :fault-limit 1)))
      (if refusal
          (make-result :complaint refusal)
          (judge-built compiler folder board)))))

(defun draw-depth-trial (seed boards)
  "The board has a source of its own, so that a seed gives one program on each board."
  (let* ((board (choose (make-chance (format nil "nested depths board ~d" seed)) boards))
         (stack (board-stack board))
         (levels (draw-levels (make-chance (format nil "nested depths ~d" seed))
                              (stack-facts-lines stack)
                              (stack-facts-levels stack))))
    (make-trial :name (format nil "~d" seed)
                :place (board-name board)
                :drawn (cons board levels))))

(defun list-depth-trials (first count boards)
  (loop for seed from first
        repeat count
        collect (draw-depth-trial seed boards)))

(defun print-shares (depths)
  "How close the programs come to their figures, and the least and most bytes that stay free."
  (let ((shares (loop for depth in depths
                      collect (round (* 100 (/ (depth-used depth) (depth-most depth))))))
        (gaps (loop for depth in depths
                    collect (- (depth-most depth) (depth-used depth)))))
    (print-line "they use ~d% to ~d% of the figure and leave ~d to ~d bytes"
                (reduce #'min shares) (reduce #'max shares)
                (reduce #'min gaps) (reduce #'max gaps))))

(defun find-best-share (depths)
  (loop for depth in depths
        maximize (/ (depth-used depth) (depth-most depth))))

(defun judge-shares (results)
  "Fails a run in which no program comes close to its figure."
  (let ((depths (remove nil (mapcar #'result-detail results))))
    (when depths
      (print-shares depths)

      (when (and (>= (length depths) *least-programs-of-a-share*)
                 (< (find-best-share depths) *least-best-share*))
        "no program uses 9/10 of its figure, so the test has gone weak"))))

(defparameter *depths-suite*
  (make-suite :name "depths"
              :default-count 30
              :list-trials #'list-depth-trials
              :judge #'judge-depth
              :summary "~d of ~d programs stay within the figure"
              :judge-whole #'judge-shares
              :takes #'board-stack
              :refusal (format nil "depths runs on FeatherF405 and QemuMicrobit only, since ~
                                    QEMU's RISC-V boards run a line that a program sets waiting ~
                                    as a plain call")))
