;;;; Builds a program that prints what the encoders give, and asks GNU as for the same words.

(in-package :arm64-encodings)

(defconstant values-of-a-function 200)

(defparameter *settings* "build: Project = Project {
    entry = \"src/main.ves\",
    target = LinuxX86_64,
    proof = Flow,
}
")

(defparameter *helpers* "module Cases {
    use Arm64::Encoding::Encoder
    use Arm64::Selection::Immediates
    use Arm64::Lanes::LaneAccess
    use Arm64::Lanes::LaneCodes
    use Arm64::Lanes::LanePatterns

    told(holds: bool) = u32 {
        when holds {
            true -> 1
            false -> 0
        }
    }

    show(value: u32) = none {
        Linux::log_unsigned(value)
        Linux::log_line()
    }

    sum(value: u64) = u32 {
        when Immediates::sum_field(value) {
            Some(field) -> field
            Nothing -> 0xFFFF_FFFF
        }
    }

    logic(value: u64, is_wide: bool) = u32 {
        when Immediates::logic_field(value, is_wide) {
            Some(field) -> field
            Nothing -> 0xFFFF_FFFF
        }
    }

    refused(value: u64, is_wide: bool) = u32 {
        when Immediates::logic_field(value, is_wide) {
            Some(_) -> 1
            Nothing -> 0
        }
    }

    access(size: u32, is_load: bool, is_signed: bool) = Encoder::Access {
        Encoder::Access { size = size, is_load = is_load, is_signed = is_signed }
    }
")

(defun split-into-parts (cases)
  (loop for rest-cases on cases by (lambda (list) (nthcdr values-of-a-function list))
        collect (subseq rest-cases 0 (min values-of-a-function (length rest-cases)))))

(defun write-main-source (part-count)
  (format nil "use Cases

reactor Main {
    owns out: Stdout = stdout

    on start {
~{        Cases::show_~D()~%~}        Linux::exit(0)
    }
}
"
          (loop for number from 1 to part-count
                collect number)))

(defun write-cases-source (parts)
  (with-output-to-string (stream)
    (write-string *helpers* stream)

    (loop for part in parts
          for number from 1
          do (format stream "~%    show_~D() = none {~%" number)
             (dolist (one part)
               (format stream "        show(~A)~%" (encoding-value one)))
             (format stream "    } $ {~%        public~%    }~%"))

    (format stream "}~%")))

(defparameter *encoder-files*
  '("encoding/encoder.ves" "selection/immediates.ves" "lanes/lane_access.ves"
    "lanes/lane_codes.ves" "lanes/lane_patterns.ves"))

(defun run-encoders (scratch cases)
  "The words that the program prints, as texts."
  (dolist (folder '("encoding" "selection" "lanes"))
    (make-folder (join-path scratch "src/arm64" folder)))

  (dolist (name *encoder-files*)
    (copy-file (project-path "ves/arm64" name) (join-path scratch "src/arm64" name)))

  (let ((parts (split-into-parts cases))
        (program (join-path scratch "build/program")))
    (write-text (join-path scratch "build.ves") *settings*)
    (write-text (join-path scratch "src/main.ves") (write-main-source (length parts)))
    (write-text (join-path scratch "src/cases.ves") (write-cases-source parts))

    (let ((built (run-program (list (find-compiler) scratch))))
      (cond ((is-file program)
             (read-printed program))
            (t
             (format *error-output* "~A~%" (cut-text (outcome-errors built) 3000))
             :failed)))))

(defun is-number-word (word)
  (every #'digit-char-p word))

(defun read-printed (program)
  "The numbers that the program prints, or :failed after what it prints in place of one."
  (let* ((words (split-words (outcome-errors (run-program (list program)))))
         (place (position-if-not #'is-number-word words)))
    (cond (place
           (format *error-output* "the program stops after ~D numbers: ~{~A~^ ~}~%"
                   place (subseq words place (min (length words) (+ place 8))))
           :failed)
          (t words))))

(defun run-checked (words folder)
  (let ((outcome (run-program words :folder folder)))
    (unless (has-succeeded outcome)
      (error "~{~A~^ ~} ended with ~A: ~A"
             words (outcome-code outcome) (cut-text (outcome-errors outcome) 2000)))

    outcome))

(defun assemble-texts (scratch cases)
  "The words GNU as writes for the cases, or NIL after it has left relocations."
  (write-text (join-path scratch "all.s") (format nil "~{~A~%~}" (mapcar #'encoding-text cases)))

  (run-checked '("aarch64-linux-gnu-as" "-march=armv8-a" "-o" "all.o" "all.s") scratch)
  (run-checked '("aarch64-linux-gnu-objcopy" "-O" "binary" "-j" ".text" "all.o" "all.bin") scratch)

  (let ((relocated (outcome-output (run-program '("aarch64-linux-gnu-objdump" "-r" "all.o")
                                                :folder scratch))))
    (cond ((contains "R_AARCH64" relocated)
           (format *error-output* "the assembler left relocations:~%~A~%" (cut-text relocated 500))
           nil)
          (t
           (let ((whole (read-bytes (join-path scratch "all.bin"))))
             (loop for start from 0 below (length whole) by 4
                   collect (loop for i below (min 4 (- (length whole) start))
                                 sum (ash (aref whole (+ start i)) (* 8 i)))))))))
