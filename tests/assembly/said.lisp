;;;; Asks Ves what each instruction writes, and compares that with what it changed.

(in-package :assembly-writes)

(defconstant lines-of-a-case 9)

(defun write-said-source (machine cases)
  (with-output-to-string (stream)
    (loop for text across cases
          for index from 0
          do (format stream "t_~D() = never {
    asm touches ~A {
        ~A
        ~A
    }
} $ {
    naked
}

"
                     index
                     (machine-spare machine)
                     text
                     (format nil (machine-again machine) (format nil "t_~D" index))))

    (format stream "reactor Main {
    on start {
        t_0()
    }
}
")))

(defun name-x86-register (name)
  "The name of the whole register for the name of a part of it."
  (or (loop for base in (split-words "ax cx dx bx sp bp si di")
            for byte-name in (split-words "al cl dl bl spl bpl sil dil")
            when (member name (list (format nil "e~A" base) base (format nil "r~A" base) byte-name)
                         :test #'string=)
              return (format nil "r~A" base))
      (let ((found (find-match "\\A(r\\d+)[dwb]$" name)))
        (if found
            (second found)
            name))))

(defun name-riscv-register (name)
  (let ((number (position name
                          (split-words "zero ra sp gp tp t0 t1 t2 s0 s1 a0 a1 a2 a3 a4 a5 a6 a7 s2
                            s3 s4 s5 s6 s7 s8 s9 s10 s11 t3 t4 t5 t6")
                          :test #'string=)))
    (cond (number (format nil "x~D" number))
          ((string= name "fp") "x8")
          (t name))))

(defun name-whole-register (kind name)
  "One name for each register."
  (cond ((string= kind "arm64")
         (let* ((plain (cond ((string= name "lr") "x30")
                             ((string= name "fp") "x29")
                             (t name)))
                (found (find-match "\\Aw(\\d+)$" plain)))
           (if found (format nil "x~A" (second found)) plain)))
        ((starts-with "thumb" kind)
         (or (cdr (assoc name '(("sb" . "r9") ("sl" . "r10") ("fp" . "r11") ("ip" . "r12"))
                         :test #'string=))
             name))
        ((starts-with "riscv" kind) (name-riscv-register name))
        (t (name-x86-register name))))

(defun find-case (at-line)
  (floor (- (parse-integer at-line) 3) lines-of-a-case))

(defun find-told (kind setup machine scratch cases)
  "For each case the registers V1204 names, or :refused."
  (let ((folder (join-path scratch "said"))
        (told (make-array (length cases) :initial-element nil)))
    (make-folder (join-path folder "src"))
    (make-folder (join-path folder "build"))
    (write-text (join-path folder "build.ves") (find-build-text setup (setup-process setup)))
    (write-text (join-path folder "src/main.ves") (write-said-source machine cases))

    (let ((errors (outcome-errors (run-tool (list (find-compiler) folder "all")))))
      (loop for (nil name at-line)
              in (find-matches
                  (format nil "(?m)^error\\[V1204\\]: this instruction writes (\\w+), which ~
                               touches does not name\\nat src/main\\.ves:(\\d+)")
                  errors)
            do (pushnew (name-whole-register kind name)
                        (aref told (find-case at-line))
                        :test #'string=))

      (loop for (nil at-line)
              in (find-matches
                  "(?m)^error\\[(?!V1204)V\\d+\\].*\\nat src/main\\.ves:(\\d+)" errors)
            do (setf (aref told (find-case at-line)) :refused)))

    told))

(defun join-sorted (names)
  (join-texts (sort (copy-list names) #'string<) ", "))

(defun report-writes (kind cases told ran)
  "Prints what is wrong and the summary. Returns the exit code."
  (let ((wrong 0)
        (checked 0)
        (loose nil))
    (loop for text across cases
          for named across told
          for (first-run second-run lent) in ran
          unless (or (eq first-run :left-memory)
                     (eq second-run :left-memory)
                     (eq named :refused))
            do (incf checked)
               (let* ((changed (union first-run
                                      (if (eq lent :left-memory)
                                          (cons "memory" second-run)
                                          second-run)
                                      :test #'string=))
                      (missing (set-difference changed named :test #'string=))
                      (unchanged (set-difference named changed :test #'string=)))
                 (cond (missing
                        (incf wrong)

                        (when (<= wrong 40)
                          (format t "WRONG: ~A changes ~A, and V1204 names ~A~%"
                                  text
                                  (join-sorted missing)
                                  (if named (join-sorted named) "nothing"))))
                       (unchanged
                        (push (cons text unchanged) loose)))))

    (when (environment-text "LOOSE")
      (loop for (text . names) in (reverse loose)
            do (format t "no change seen: ~A: ~A~%" text (join-sorted names))))

    (format t "~A: ~D of ~D instructions that ran change only what V1204 names. ~D left the test ~
               memory, ~D did not change a register that V1204 names~%"
            kind (- checked wrong) checked (- (length cases) checked) (length loose))

    (if (and (plusp checked) (zerop wrong)) 0 1)))
