;;;; Reads finished programs and stops at an instruction that ARMv6-M lacks:
;;;; read_program.lisp PROGRAM...

;; The emulator lets IT, CBZ and MRS of BASEPRI pass on a Cortex-M0, so a run does not find them.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-parts "package" "image" "codes"
                       "walk")

(in-package :small-thumb)

(defun check-program (path tally)
  (let ((bytes (read-bytes path)))
    (if (is-elf bytes)
        (let* ((walk (walk-image-code (read-image bytes)))
               (unread (find-unread walk)))
          (if (walk-faults walk)
              (count-bad tally (format nil "~A: ~{~A~^; ~}" path (walk-faults walk)))
              (count-good tally (format nil "~A: ~D instructions, ~D places that nothing reaches"
                                        path (count-steps walk) (length unread)))))
        (count-bad tally (format nil "~A is no ELF file of 32 bits" path)))))

(defun main (&key words)
  (let ((tally (make-tally)))
    (dolist (path words)
      (check-program path tally))

    (report-tally tally "programs hold instructions of ARMv6-M alone")))

(run-driver #'main
            :about "Reads every instruction of finished programs for the Cortex-M0."
            :words "PROGRAM...")
