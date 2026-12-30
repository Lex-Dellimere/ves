;;;; Builds and runs every project of tests/boards: run_boards.lisp [pattern of a name].

;; VES is the compiler. With VIRT=64 the projects for QemuVirt are built for QemuVirt64, and with
;; VIRT=microbit for the Cortex-M0 of QEMU's machine microbit. With VIRT=pc they are built for QemuPC,
;; and with VIRT=pico the projects for Pico2 are built for Pico.
;; With TAKE=1 what a board prints becomes its expected.txt. Read the change before you keep it.
;; Where a moved project prints something else or takes longer, files of its own stand beside the
;; others, such as expected_pico.txt and arguments_pico.txt.
;; A project for Pico2 or Rover runs on tests/boards/simulator, on_a_board needs a chip.
;; With the first word pins in arguments.txt a Feather runs there too, since QEMU has no ports.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-boards
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-boards)

(defparameter *sources* (project-path "tests/boards"))
(defparameter *shared* (project-path "tests/programs/shared"))

(ves-loader:load-parts "lisp/moved_boards" "lisp/machines")

(defstruct setting
  compiler
  lines-shown
  work)

(defun list-boards (filter)
  (let ((move (find-move)))
    (choose-names (remove-if-not (lambda (name)
                                   (and (is-file (join-path *sources* name "build.ves"))
                                        (not (code-size:is-too-exact name))
                                        (or (null move) (fits-move move name))))
                                 (list-folders *sources*))
                  filter)))

(defun prepare-board (name folder)
  (let ((build (join-path folder "build.ves"))
        (show (join-path folder "src/show.ves")))
    (copy-file (join-path *shared* "show.ves") show)
    (copy-folder (join-path *sources* name) folder)

    (unless (contains "target = Linux" (read-text build))
      (delete-path show))

    (when (find-move)
      (move-project (find-move) folder))

    (when (equal (environment-text "VIRT") "64")
      (replace-in-file build "board = QemuVirt," "board = QemuVirt64,"))

    (write-text build (code-size:add-code-size (read-text build)))))

(defun decode-latin (bytes)
  "Each byte is a character of its own, so that nothing is lost on the way back."
  (map 'string #'code-char bytes))

(defun encode-latin (text)
  (map '(vector (unsigned-byte 8)) #'char-code text))

(defun describe-refusal (printed)
  "The code on the first line of the messages, and the line number at the end of the second."
  (destructuring-bind (&optional (first-line "") (second-line "") &rest others)
      (split-lines printed)
    (declare (ignore others))

    (let ((code (second (find-match "^error\\[(V[0-9]*)\\]" first-line)))
          (place (second (find-match ":([0-9]*)$" second-line))))
      (format nil "~{~A~^ ~}" (remove nil (list code place))))))

(defun judge-refusal (source built)
  (let ((wanted (string-trim '(#\Newline) (read-text (join-path source "refused.txt"))))
        (got (describe-refusal (outcome-errors built))))
    (cond ((string/= got wanted)
           (format nil "wanted ~A, got ~A" wanted (if (string= got "") "no error" got)))
          ((has-succeeded built)
           "is refused, and the compiler ends with 0"))))

(defun run-with-late-input (words input seconds)
  "A port drops what arrives before the program turns it on, so the input comes after 3 seconds
and stays open for 15 more. Returns the outcome, and all that the program printed."
  (with-program (program words :seconds seconds)
    (let ((pieces nil))
      (flet ((collect-output (longest)
               (loop with end = (+ (get-internal-real-time)
                                   (* longest internal-time-units-per-second))
                     for left = (/ (- end (get-internal-real-time))
                                   internal-time-units-per-second)
                     while (plusp left)
                     for piece = (read-output-piece program :seconds left)
                     while piece
                     do (push piece pieces))))
        (collect-output 3)
        (send-input program input)
        (collect-output 15))

      (let ((outcome (finish-program program :form :bytes)))
        (values outcome
                (apply #'concatenate
                       '(vector (unsigned-byte 8))
                       (reverse (cons (outcome-output outcome) pieces))))))))

(defun run-board (source folder words seconds)
  "The outcome, and all that the program printed."
  (let ((all-words (append words (list (join-path folder "build/program"))))
        (input (join-path source "input.txt")))
    (if (is-file input)
        (run-with-late-input all-words (read-bytes input) seconds)
        (let ((outcome (run-program all-words :form :bytes :seconds seconds)))
          (values outcome (outcome-output outcome))))))

(defun redact-addresses (text)
  (replace-matches
   " (link|status) 0x[0-9a-f]*"
   (replace-matches "(?m)^(.*?)(a check failed|the core stopped|fault) at 0x[0-9a-f]*"
                    text
                    (lambda (match)
                      (concatenate 'string (second match) (third match))))
   (lambda (match)
     (format nil " ~A" (second match)))))

(defun find-board-code (outcome is-pc)
  "The exit code of the program. A PC in QEMU ends with 0, or with 2 * code + 1."
  (let ((code (find-shell-code outcome)))
    (if (and is-pc (oddp code) (> code 1))
        (floor code 2)
        code)))

(defun describe-printed (outcome output is-pc)
  "The output, the errors without the note on the clock, the exit code, and no addresses."
  (let ((errors (remove-if (lambda (line) (contains "icount sleep disabled" line))
                           (split-lines (decode-latin (outcome-errors outcome))))))
    (encode-latin
     (redact-addresses
      (format nil "~A~{~A~%~}exit ~D~%"
              (decode-latin output) errors (find-board-code outcome is-pc))))))

(defun judge-writes (source folder)
  (let ((log (join-path folder "log.txt"))
        (made (join-path folder "made.txt"))
        (wanted (join-path source "writes.txt")))
    (write-bytes made
                 (encode-latin
                  (format nil "~{~A~%~}"
                          (remove-if-not (lambda (line)
                                           (and (find-match "(?i)write" line)
                                                (not (find-match "NVIC|PPB" line))))
                                         (when (is-file log)
                                           (split-lines (decode-latin (read-bytes log))))))))

    (unless (has-same-bytes wanted made)
      (format nil "writes ~A" (describe-diff wanted made :lines 6 :width 1000)))))

(defun name-taken-file (source)
  "Where TAKE=1 keeps what the board prints."
  (join-path source (if (find-move)
                        (format nil "expected_~A.txt" (move-name (find-move)))
                        "expected.txt")))

(defun judge-run (name folder setting)
  (let* ((source (join-path *sources* name))
         (build (read-text (join-path folder "build.ves")))
         (expected (find-own-file source "expected"))
         (printed (join-path folder "printed.txt")))
    (multiple-value-bind (words seconds) (find-machine source folder build)
      (multiple-value-bind (outcome output) (run-board source folder words seconds)
        (write-bytes printed
                     (describe-printed outcome output (contains "board = QemuPC" build)))

        (when (and (environment-text "TAKE") (not (has-same-bytes expected printed)))
          (copy-file printed (name-taken-file source))
          (setf expected (find-own-file source "expected")))

        (or (and (is-file (join-path source "writes.txt"))
                 (judge-writes source folder))
            (unless (has-same-bytes expected printed)
              (describe-diff expected printed
                             :lines (setting-lines-shown setting)
                             :width 1000)))))))

(defun check-board (name setting)
  (let ((source (join-path *sources* name))
        (folder (join-path (setting-work setting) name)))
    (prepare-board name folder)

    (let ((built (build-project (setting-compiler setting) folder :seconds 20)))
      (cond ((is-file (join-path source "refused.txt"))
             (judge-refusal source built))
            ((not (is-executable (join-path folder "build/program")))
             (format nil "does not compile: ~A" (join-first-lines (outcome-errors built) 4)))
            ((not (has-succeeded built))
             (format nil "builds, and the compiler ends with ~A" (find-shell-code built)))
            (t
             (judge-run name folder setting))))))

(defun main (&key words)
  (prepare-simulator)

  (with-work-folder (work)
    (let ((setting (make-setting
                    :compiler (find-compiler)
                    :lines-shown (parse-integer (environment-text "LINES_SHOWN" "6"))
                    :work work)))
      (report-tally (check-all (lambda (name) (check-board name setting))
                               (list-boards (first words))
                               :jobs 4)
                    "board programs pass"))))

(run-driver #'main
            :about "Builds and runs every project of tests/boards."
            :words "[pattern of a name]")
