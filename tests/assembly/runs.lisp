;;;; Makes one program that holds every case, runs each case and finds what changed.

(in-package :assembly-writes)

(defun list-values (seed)
  "Every register holds an address inside the test memory, so that a sum of two of them stays
inside too."
  (destructuring-bind (first-value step-size)
      (nth seed '((#x100000 64) (#x140000 96) (#x100000 64)))
    (loop for number below 32
          collect (+ first-value (* step-size (+ number 1 (mod seed 2)))))))

(defun write-load (machine values)
  (replace-matches "VALUE(\\d+)" (machine-load-text machine)
                   (lambda (parts)
                     (format nil "~D" (aref values (parse-integer (second parts)))))))

(defun write-program-text (machine cases seed)
  "In the third program the test memory can't be written."
  (let ((load-text (write-load machine (coerce (list-values seed) 'vector)))
        (word (if (= (machine-word machine) 8) ".quad" ".long")))
    (with-output-to-string (stream)
      (format stream "~A.text~%.globl _start~%~A_start:~%~A~%"
              (machine-head machine) (machine-entry machine) (machine-start-text machine))

      (loop for text across cases
            for index from 0
            do (format stream "~Ac_~D:~%~A~%~A~%~A~%"
                       (machine-entry machine) index load-text text (machine-save-text machine)))

      (format stream "~%.section .rodata~%.balign 8~%table:~%")

      (dotimes (index (length cases))
        (format stream "~A c_~D~%" word index))

      (if (= seed 2)
          (format stream "~%.section .lent,\"a\"~%.fill 0x1400000, 1, 0~%")
          (format stream "~%.section .lent,\"aw\",%nobits~%.space 0x1400000~%")))))

(defun run-or-give-up (words folder)
  (let ((outcome (run-tool words :folder folder)))
    (unless (has-succeeded outcome)
      (give-up "~A" (cut-text (outcome-errors outcome) 3000)))))

(defun make-program (setup machine scratch cases seed)
  "Returns the path of the program."
  (let ((name (format nil "run_~D" seed))
        (tools (setup-tools setup)))
    (write-text (join-path scratch (format nil "~A.s" name))
                (write-program-text machine cases seed))

    (run-or-give-up (append (list (format nil "~Aas" tools))
                            (setup-options setup)
                            (list "-o" (format nil "~A.o" name) (format nil "~A.s" name)))
                    scratch)
    (run-or-give-up (append (list (format nil "~Ald" tools))
                            (machine-flags machine)
                            (list "-Ttext=0x4000000" "--section-start=.lent=0x100000" "-o" name
                                  (format nil "~A.o" name)))
                    scratch)

    (join-path scratch name)))

(defun read-after (machine bytes)
  "The values of the registers that a case wrote out."
  (let ((size (machine-word machine)))
    (loop for place below (length (machine-registers machine))
          collect (loop for i below size
                        sum (ash (aref bytes (+ (* place size) i)) (* 8 i))))))

(defun find-changed (kind machine program index seed)
  "The registers that the case changes, or :left-memory if it does not come back with them."
  (let* ((registers (machine-registers machine))
         (ran (run-program (append (machine-runner machine)
                                   (list program (format nil "~D" index)))
                           :seconds 20
                           :form :bytes)))
    (if (or (outcome-timed-out ran)
            (not (eql (outcome-code ran) 0))
            (/= (length (outcome-output ran)) (* (machine-word machine) (length registers))))
        :left-memory
        (let ((before (coerce (list-values seed) 'vector)))
          (loop for register in registers
                for after in (read-after machine (outcome-output ran))
                for place from 0
                for number = (if (starts-with "riscv" kind)
                                 (parse-integer register :start 1)
                                 place)
                unless (= after (aref before number))
                  collect register)))))

(defun run-cases (kind machine programs count)
  "For each case what it changes in each of the three programs."
  (run-jobs (lambda (index)
              (loop for program in programs
                    for seed from 0
                    collect (find-changed kind machine program index seed)))
            (loop for index below count
                  collect index)))
