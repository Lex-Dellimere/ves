;;;; Checks what ConstantTime::Arm64Lanes says an instruction for lanes reads and writes.

;; VES=<compiler> lane_effects.lisp SOURCE_FOLDER SCRATCH_FOLDER. SOURCE_FOLDER is
;; ves/constant_time. The assembler makes each instruction from its text, and the registers in that
;; text say what the reader has to answer.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")

(defpackage :arm64-lane-effects
  (:use :cl :ves-base :ves-base/patterns))

(in-package :arm64-lane-effects)

(ves-loader:load-parts "lane_effect_texts")

(defparameter *program* "use ConstantTime::Arm64Lanes

tell(code: u32) = none {
    effect = Arm64Lanes::read(code)
    is_known = Arm64Lanes::knows(code)
    Linux::log_unsigned(when is_known {
        true -> 1
        false -> 0
    })

    Linux::log_line()
    Linux::log_unsigned(effect.reads)
    Linux::log_line()
    Linux::log_unsigned(effect.writes)
    Linux::log_line()
}

reactor Main {
    on start {
CALLS        Linux::exit(0)
    }
}
")

(defparameter *settings* "build: Project = Project {
    entry = \"src/main.ves\",
    target = LinuxX86_64,
    proof = Flow,
}
")

(defun list-texts (block-of-texts)
  (loop for line in (split-lines (string-trim '(#\Newline) block-of-texts))
        append (mapcar (lambda (text) (string-trim " " text))
                       (split-text line "|"))))

(defun find-bit (register)
  "The bit of a register in what the reader answers."
  (let ((number (parse-integer register :start 1)))
    (ash 1 (if (find (char register 0) "wx")
               number
               (+ 33 (min number 30))))))

(defun list-registers (text)
  (mapcar #'first (find-matches "\\b[bhsdqvwx]\\d+" (subseq text (position #\Space text)))))

(defun find-wanted (text)
  "That it is known, what it reads and what it writes."
  (let* ((registers (list-registers text))
         (written (first registers))
         (keeps-old (or (starts-with "+" text) (string= written "v30")))
         (read-bits (append (mapcar #'find-bit (rest registers))
                            (when keeps-old
                              (list (find-bit written))))))
    (list 1
          (reduce #'+ (remove-duplicates read-bits))
          (find-bit written))))

(defun run-checked (words folder)
  (let ((outcome (run-program words :folder folder)))
    (unless (has-succeeded outcome)
      (error "~{~A~^ ~} ended with ~A: ~A"
             words (outcome-code outcome) (cut-text (outcome-errors outcome) 2000)))

    outcome))

(defun assemble-texts (scratch texts)
  "The words GNU as writes for the instructions."
  (write-text (join-path scratch "all.s")
              (format nil "~{~A~%~}"
                      (mapcar (lambda (text) (string-left-trim "+" text)) texts)))

  (run-checked '("aarch64-linux-gnu-as" "-o" "all.o" "all.s") scratch)
  (run-checked '("aarch64-linux-gnu-objcopy" "-O" "binary" "-j" ".text" "all.o" "all.bin")
               scratch)

  (let ((whole (read-bytes (join-path scratch "all.bin"))))
    (loop for start from 0 below (length whole) by 4
          collect (loop for i below (min 4 (- (length whole) start))
                        sum (ash (aref whole (+ start i)) (* 8 i))))))

(defun write-project (source scratch codes)
  (dolist (name '("arm64_lanes.ves" "effects.ves"))
    (copy-file (join-path source name) (join-path scratch "src/constant_time" name)))

  (write-text (join-path scratch "src/main.ves")
              (replace-text *program* "CALLS"
                            (format nil "~:{        tell(0x~(~X~))~%~}" (mapcar #'list codes))))
  (write-text (join-path scratch "build.ves") *settings*))

(defun group-in-threes (numbers)
  (loop for rest-numbers on numbers by #'cdddr
        collect (subseq rest-numbers 0 (min 3 (length rest-numbers)))))

(defun read-answers (scratch)
  "What the program tells of each code, or NIL after it has said why it was not built."
  (let ((built (run-program (list (find-compiler) scratch)))
        (program (join-path scratch "build/program")))
    (cond ((is-file program)
           (group-in-threes
            (mapcar #'parse-integer (split-words (outcome-errors (run-program (list program)))))))
          (t
           (format *error-output* "~A~%" (cut-text (outcome-errors built) 3000))
           nil))))

(defun spell-answer (answer)
  (format nil "(~{~D~^, ~})" answer))

(defun list-wrong (known unknown answers)
  (append
   (loop for text in known
         for answer in answers
         unless (equal answer (find-wanted text))
           collect (format nil "~A: ~A, wanted ~A"
                           text (spell-answer answer) (spell-answer (find-wanted text))))
   (loop for text in unknown
         for answer in (nthcdr (length known) answers)
         unless (zerop (first answer))
           collect (format nil "~A is known" text))))

(defun check-answers (known unknown answers)
  "Prints the faults and the count, and returns the exit code."
  (let* ((count (+ (length known) (length unknown)))
         (wrong (append (list-wrong known unknown answers)
                        (when (/= (length answers) count)
                          (list (format nil "~D answers" (length answers)))))))
    (dolist (line wrong)
      (print-line "~A" line))

    (print-line "~D of ~D instructions are read right" (- count (length wrong)) count)

    (if (and (plusp count) (null wrong)) 0 1)))

(defun make-absolute (path)
  (if (starts-with "/" path)
      path
      (join-path (sb-posix:getcwd) path)))

(defun compare-effects (source scratch)
  (when (is-folder scratch)
    (delete-folder scratch))

  (make-folder (join-path scratch "src/constant_time"))

  (let* ((known (list-texts *known-texts*))
         (unknown (list-texts *unknown-texts*))
         (codes (assemble-texts scratch (append known unknown))))
    (write-project source scratch codes)

    (let ((answers (read-answers scratch)))
      (if answers
          (check-answers known unknown answers)
          1))))

(defun main (&key words)
  (destructuring-bind (source scratch) words
    (compare-effects (make-absolute source) (make-absolute scratch))))

(run-driver #'main
            :about "Checks what the reader says of the registers of each instruction for lanes."
            :words "SOURCE_FOLDER SCRATCH_FOLDER")
