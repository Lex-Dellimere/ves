;;;; Builds a project with one function for each case, and reads the bytes of each.

(in-package :assembly-instructions)

(defconstant calls-of-a-function 400)
(defconstant lines-of-a-case 10)

(defun write-case-functions (stream setup cases)
  "cases: pairs of a name and a text."
  (loop for (name . text) in cases
        do (format stream "~A() = never {
    asm touches ~A {
        ~A
        ~A
    }
} $ {
    naked
}

"
                   name
                   (setup-touches setup)
                   (replace-text (spell-two-lines text) "@" "x")
                   (setup-end setup))))

(defun write-calling-functions (stream setup names starts)
  (dolist (start starts)
    (format stream "all_~D() = never {
    asm touches ~A {
~{        ~A~%~}        ~A
    }
} $ {
    naked
}

"
            start
            (setup-touches setup)
            (loop for name in (subseq names
                                      start
                                      (min (length names) (+ start calls-of-a-function)))
                  collect (format nil "~A ~A" (setup-call setup) name))
            (setup-end setup))))

(defun write-reactor (stream starts)
  (format stream "reactor Main {
    var turn: u32 = 0

    on start {
        when turn {
~{            ~D -> all_~:*~D()~%~}            _ -> none
        }
    }

    on every 1s {
        turn = turn +% 1
    }
}
"
          starts))

(defun write-source (setup cases)
  (let* ((names (mapcar #'car cases))
         (starts (loop for start from 0 below (length names) by calls-of-a-function
                       collect start)))
    (with-output-to-string (stream)
      (write-case-functions stream setup cases)
      (write-calling-functions stream setup names starts)
      (write-reactor stream starts))))

(defun build-cases (compiler setup folder target cases)
  (make-folder (join-path folder "build"))
  (write-text (join-path folder "build.ves") (find-build-text setup target))
  (write-text (join-path folder "src/main.ves") (write-source setup cases))

  (run-tool (list compiler folder "all") :folder folder))

(defun read-refusals (outcome count)
  "A table of the cases that the build stops at, and the messages that are about no case."
  (let ((refused (make-hash-table))
        (other nil))
    (loop for (nil code title at-line)
            in (find-matches "(?m)^error\\[(V\\d+)\\]: ?(.*)\\nat src/main\\.ves:(\\d+)"
                             (outcome-errors outcome))
          do (multiple-value-bind (place line-of-case)
                 (floor (- (parse-integer at-line) 3) lines-of-a-case)
               (if (and (< place count) (< line-of-case 2))
                   (setf (gethash place refused) (format nil "~A ~A" code title))
                   (push (format nil "~A ~A at line ~A" code title at-line) other))))

    (values refused (reverse other))))

(defun read-made-symbols (setup program)
  "The address and the size of each function of a case."
  (let ((outcome (run-tool (list (format nil "~Anm" (setup-tools setup)) "-S" program)))
        (held (make-hash-table :test 'equal)))
    (loop for (nil place size name) in (find-matches "(?m)^(\\w+) (\\w+) \\w (t_\\d+)$"
                                                    (outcome-output outcome))
          do (setf (gethash name held)
                   (cons (logandc2 (parse-integer place :radix 16) (setup-low-bit setup))
                         (parse-integer size :radix 16))))

    held))

(defun read-made-bytes (setup program indexes)
  "The bytes of each case, without the instruction that ends its function."
  (let ((held (read-made-symbols setup program))
        (whole (read-bytes program))
        (made (make-hash-table)))
    (multiple-value-bind (start offset) (find-section-place setup program)
      (dolist (index indexes)
        (destructuring-bind (place . size) (gethash (format nil "t_~D" index) held)
          (let ((first-byte (+ (- place start) offset)))
            (setf (gethash index made)
                  (subseq whole first-byte (+ first-byte size (- (setup-end-size setup)))))))))

    made))

(defun choose-compiler (setup target is-for-chip)
  "A process may not hold an instruction of the chip, so those go to the compiler in VES_FREE."
  (if (and is-for-chip
           (string= target (setup-process setup))
           (starts-with "Linux" target))
      (environment-text "VES_FREE")
      (find-compiler)))

(defun demand-only-refusals (target outcome refused other)
  (when (or other
            (not (member (outcome-code outcome) '(0 1)))
            (and (string/= (outcome-errors outcome) "") (zerop (hash-table-count refused))))
    (give-up "~A: the build stops for another reason, exit ~A: ~{~A~^, ~} ~A"
             target
             (outcome-code outcome)
             (subseq other 0 (min 5 (length other)))
             (cut-text (outcome-errors outcome) 1500))))

(defun build-ours (setup scratch cases target is-for-chip)
  "The bytes the build writes for each case, and the messages for those it stops at."
  (let* ((folder (join-path scratch target))
         (program (join-path folder "build/program"))
         (compiler (choose-compiler setup target is-for-chip))
         (every (loop for test-case in cases
                      for index from 0
                      collect (cons (format nil "t_~D" index) (test-case-text test-case)))))
    (when (is-file program)
      (delete-path program))

    (let ((outcome (build-cases compiler setup folder target every)))
      (multiple-value-bind (refused other) (read-refusals outcome (length cases))
        (demand-only-refusals target outcome refused other)

        (let ((left (loop for index below (length cases)
                          unless (gethash index refused)
                            collect index)))
          (when (plusp (hash-table-count refused))
            (let ((kept (coerce every 'vector)))
              (setf outcome (build-cases compiler setup folder target
                                         (loop for index in left
                                               collect (aref kept index))))))

          (when (or (string/= (outcome-errors outcome) "") (not (is-file program)))
            (give-up "~A: the build stops, exit ~A: ~A"
                     target (outcome-code outcome) (cut-text (outcome-errors outcome) 3000)))

          (values (read-made-bytes setup program left) refused))))))
