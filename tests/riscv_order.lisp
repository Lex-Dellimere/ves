;;;; Stops when an access to a device or an atomic change of a RISC-V program has no order.

;; VES is the compiler. QEMU runs every access in order, so it can't show a missing fence. On a chip
;; a fence iorw,iorw stands in front of each access to a device, and a fence i,iorw behind each read
;; of one. An atomic change has the bits aq and rl on every RISC-V target.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :riscv-order
  (:use :cl :ves-base))

(ves-loader:load-parts "riscv_order/programs" "riscv_order/code" "riscv_order/order")

(in-package :riscv-order)

(defun build-program (compiler folder task)
  "The bytes of the program, or NIL and what the compiler printed."
  (write-text (join-path folder "build.ves") (task-settings task))
  (write-text (join-path folder "src/main.ves") (task-source task))

  (let ((outcome (run-program (list compiler folder) :seconds 60))
        (path (join-path folder "build/program")))
    (if (is-file path)
        (read-bytes path)
        (values nil (outcome-errors outcome)))))

(defun check-task (compiler task tally)
  (with-work-folder (folder)
    (multiple-value-bind (bytes printed) (build-program compiler folder task)
      (if (null bytes)
          (count-bad tally (format nil "~A: the program does not build: ~A"
                                   (task-name task) (cut-text printed 400)))
          (let* ((words (read-code-words bytes))
                 (faults (append (find-atomic-faults words)
                                 (when (task-is-on-chip task)
                                   (find-device-faults words)))))
            (if faults
                (count-bad tally (format nil "~A: ~{~A~^; ~}" (task-name task) faults))
                (count-good tally (format nil "~A: ~D fences"
                                          (task-name task) (count-fences words)))))))))

(defun main ()
  (let* ((compiler (real-path (find-compiler)))
         (tree (folder-of (folder-of compiler)))
         (tally (make-tally)))
    (dolist (task (list-tasks tree))
      (check-task compiler task tally))

    (report-tally tally "programs have every access in order")))

(run-driver #'main :about "Reads the code of RISC-V programs for accesses without order.")
