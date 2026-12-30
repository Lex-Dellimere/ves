;;;; Builds each case with Ves and with GNU as and compares the bytes of the instruction.

(in-package :assembly-places)

(defun write-far-source (setup lines)
  (format nil "far() = never {
    asm touches ~A {
        .balign 16
~{        ~A~%~}    }
} $ {
    naked
}

reactor Main {
    on start {
        far()
    }
}
"
          (setup-touches setup) lines))

(defun cut-instruction (bytes distance size)
  (let ((start (if (plusp distance) 0 (- distance))))
    (subseq bytes (min start (length bytes)) (min (+ start size) (length bytes)))))

(defun assemble-lines (setup scratch lines)
  "All bytes of GNU as, or NIL if it refuses."
  (write-text (join-path scratch "all.s")
              (format nil "~A~{~A~%~}" (setup-head setup) lines))

  (let ((made (run-tool (append (list (format nil "~Aas" (setup-tools setup)))
                                (setup-options setup)
                                (list "-o" "all.o" "all.s"))
                        :folder scratch)))
    (when (has-succeeded made)
      (run-tool (list (format nil "~Aobjcopy" (setup-tools setup))
                      "-O" "binary" "-j" ".text" "all.o" "all.bin")
                :folder scratch)

      (read-bytes (join-path scratch "all.bin")))))

(defun read-far-bytes (setup program)
  "The bytes of the program from the function far on."
  (let* ((outcome (run-tool (list (format nil "~Anm" (setup-tools setup)) program)))
         (place (second (find-match "(?m)^(\\w+) \\w far$" (outcome-output outcome))))
         (address (logandc2 (parse-integer place :radix 16) (setup-low-bit setup))))
    (multiple-value-bind (start offset) (find-section-place setup program)
      (subseq (read-bytes program) (+ (- address start) offset)))))

(defstruct attempt
  wanted
  made
  printed)

(defun try-distance (kind setup scratch reach distance)
  (let* ((text (reach-text reach))
         (is-long (and (string= kind "x86")
                       (or (/= (reach-low reach) -126)
                           (and (/= distance (reach-low reach))
                                (/= distance (reach-high reach))))))
         (lines (list-case-lines kind setup text distance is-long))
         (program (join-path scratch "build/program"))
         (size (if (string= kind "x86") 6 4)))
    (write-text (join-path scratch "src/main.ves") (write-far-source setup lines))

    (when (is-file program)
      (delete-path program))

    (let* ((built (run-tool (list (find-compiler) scratch "all") :folder scratch))
           (whole (assemble-lines setup scratch lines))
           (wanted (and whole (cut-instruction whole distance size)))
           (made (and (is-file program)
                      (cut-instruction (read-far-bytes setup program) distance size))))
      (when (and made wanted (plusp (length wanted)))
        (setf made (subseq made 0 (min (length made) (length wanted)))))

      (make-attempt :wanted wanted :made made :printed (outcome-errors built)))))

(defun judge-distance (reach distance attempt tally)
  (let* ((wanted (attempt-wanted attempt))
         (made (attempt-made attempt))
         (is-right (equalp made wanted))
         (is-inside (<= (reach-low reach) distance (reach-high reach)))
         (text (format nil (reach-text reach) distance))
         (note (if made (spell-hex made) "refused")))
    (cond ((and (not is-right) (or is-inside made))
           (incf (tally-bad tally))
           (format t "WRONG: ~A gives ~A, wanted ~A: ~A~%"
                   text
                   note
                   (if (plusp (length wanted)) (spell-hex wanted) "refused")
                   (cut-text (shorten-spaces (attempt-printed attempt)) 160)))
          (t
           (count-good tally)

           (when (environment-text "ALL")
             (format t "ok: ~A ~A, GNU as ~A~%"
                     text note (if (plusp (length wanted)) (spell-hex wanted) "refuses")))))))

(defun check-reaches (kind setup scratch tally)
  (make-folder (join-path scratch "src"))
  (make-folder (join-path scratch "build"))
  (write-text (join-path scratch "build.ves") (find-build-text setup (setup-process setup)))

  (dolist (reach (list-reaches kind))
    (let ((low (reach-low reach))
          (high (reach-high reach))
          (step (reach-step reach)))
      (dolist (distance (list low high (- low step) (+ high step)))
        (judge-distance reach distance (try-distance kind setup scratch reach distance) tally)))))
