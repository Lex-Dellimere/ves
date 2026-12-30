;;;; Builds each program with its registers reserved, checks its code and runs it.

(in-package :assembly-reserved)

(defstruct reserved-run
  processor
  scratch
  how
  tally)

(defstruct work-item
  name
  files
  registers)

(defun build-program (run item)
  "Returns the folder, the program or NIL, and what the compiler did."
  (let* ((processor (reserved-run-processor run))
         (kind (processor-kind processor))
         (folder (join-path (reserved-run-scratch run) kind (work-item-name item)))
         (shared (project-path "tests/programs/shared")))
    (when (is-folder folder)
      (delete-folder folder))

    (make-folder (join-path folder "build"))
    (make-folder (join-path folder "src"))

    (unless (string= kind "board")
      (copy-file (join-path shared "show.ves") (join-path folder "src/show.ves"))
      (copy-file (join-path shared "build.ves") (join-path folder "build.ves")))

    (copy-folder (work-item-files item) folder)

    (when (processor-target processor)
      (let ((path (join-path folder "build.ves")))
        (write-text path (replace-text (read-text path) "LinuxX86_64"
                                       (processor-target processor)))))

    (append-text (join-path folder "src/main.ves")
                 (join-texts (loop for register in (work-item-registers item)
                                   collect (format nil "~%reserve ~A~%" register))))

    (let ((built (run-program (list (find-compiler) folder) :seconds 200))
          (program (join-path folder "build/program")))
      (values folder (and (is-file program) program) built))))

(defun read-arguments-of (files)
  (let ((path (join-path files "arguments.txt")))
    (when (is-file path)
      (split-words (read-text path)))))

(defun quote-printed (bytes)
  "The first 120 bytes on one line, with the ends of lines written out."
  (let ((text (map 'string #'code-char (subseq bytes 0 (min 120 (length bytes))))))
    (format nil "'~A'" (replace-text text (string #\Newline) "\\n"))))

(defun check-output (run item program)
  "NIL if the program prints what its folder expects, else what is wrong."
  (let* ((runner (processor-runner (reserved-run-processor run)))
         (ran (run-program (append runner (list program) (read-arguments-of (work-item-files item)))
                           :seconds 100
                           :form :bytes)))
    (if (outcome-timed-out ran)
        (format nil "~A runs too long" (work-item-name item))
        (let ((printed (concatenate '(vector (unsigned-byte 8))
                                    (outcome-output ran)
                                    (encode-text
                                     (format nil "exit ~D~%"
                                             (or (outcome-code ran)
                                                 (+ 128 (outcome-signal ran)))))))
              (wanted (read-bytes (join-path (work-item-files item) "expected.txt"))))
          (unless (equalp printed wanted)
            (format nil "~A prints ~A" (work-item-name item) (quote-printed printed)))))))

(defun judge-program (run item folder program built)
  "A line that starts with ok or FAIL."
  (let ((name (work-item-name item))
        (processor (reserved-run-processor run)))
    (if (not program)
        (format nil "FAIL ~A does not build: ~A"
                name (cut-text (join-texts (split-words (outcome-errors built)) " ") 200))
        (multiple-value-bind (uses count)
            (find-uses processor program (work-item-registers item))
          (let ((complaint (and (not uses)
                                (not (eq (processor-runner processor) :none))
                                (check-output run item program))))
            (cond (uses
                   (format nil "FAIL ~A: ~D uses of a reserved register, as ~{~A~^; ~}"
                           name (length uses) (subseq uses 0 (min 4 (length uses)))))
                  (complaint (format nil "FAIL ~A" complaint))
                  (t
                   (when (string= (reserved-run-how run) "all")
                     (delete-folder folder))

                   (format nil "ok ~A: ~D instructions" name count))))))))

(defun check-item (run item)
  (multiple-value-bind (folder program built) (build-program run item)
    (judge-program run item folder program built)))

(defun is-to-check (files kind only name)
  (let ((source (join-path files "src/main.ves")))
    (and (is-file source)
         (not (starts-with "refused_" name))
         (not (is-file (join-path files "refused.txt")))
         (or (string/= kind "board")
             (contains "board = " (read-text (join-path files "build.ves"))))
         (not (contains "asm touches" (read-text source)))
         (contains only name)
         (or (string= kind "board")
             (is-file (join-path files "expected.txt"))))))

(defun list-programs (run root only)
  (let ((processor (reserved-run-processor run)))
    (loop for name in (list-folders root)
          for files = (join-path root name)
          when (is-to-check files (processor-kind processor) only name)
            collect (make-work-item :name name
                                    :files files
                                    :registers (processor-registers processor)))))

(defun list-dense-items (run root)
  "One item for each register, and a failure for a register that dense does not use at all."
  (let ((processor (reserved-run-processor run))
        (dense (join-path root "reserved_dense")))
    (multiple-value-bind (folder program built)
        (build-program run (make-work-item :name "none" :files dense :registers nil))
      (declare (ignore folder))

      (unless program
        (format *error-output* "~A~%" (cut-text (outcome-errors built) 2000))

        (return-from list-dense-items nil))

      (loop for register in (processor-registers processor)
            collect (make-work-item :name (format nil "dense_~A" register)
                                    :files dense
                                    :registers (list register))
            do (unless (find-uses processor program (list register))
                 (count-bad (reserved-run-tally run)
                            (format nil "the program uses ~A nowhere when it is not reserved, ~
                                         so this test says nothing"
                                    register)))))))

(defun check-programs (run only)
  (let* ((kind (processor-kind (reserved-run-processor run)))
         (tally (reserved-run-tally run))
         (root (project-path "tests" (if (string= kind "board") "boards" "programs")))
         (is-one (string= (reserved-run-how run) "one"))
         (items (if is-one (list-dense-items run root) (list-programs run root only)))
         (vacuous (tally-bad tally))
         (results (run-jobs (lambda (item) (check-item run item)) items))
         (good (count-if (lambda (line) (starts-with "ok" line)) results)))
    (dolist (line results)
      (when (or (starts-with "FAIL" line) is-one)
        (print-line line)))

    (print-line "~A: ~D of ~D programs keep the reserved registers free" kind good (length results))

    (if (and results (= good (length results)) (zerop vacuous)) 0 1)))
