;;;; Plants a call of the wrong clock into the library. The build must stop with V9002.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :two-clocks
  (:use :cl :ves-base :ves-tests))

(in-package :two-clocks)

(defparameter *compiler* (find-compiler))
(defparameter *tree* (folder-of (folder-of *compiler*)))

;; A Cortex-M has clocks of its own, and the other cores without a system share theirs.
(defparameter *runtimes*
  '(("FeatherF405" "targets/Bare")
    ("QemuVirt" "targets/BareLevels")
    ("QemuVirt64" "targets/BareLevels")))

(defparameter *changes-for-virt*
  '(("FeatherF405" "QemuVirt")
    ("0x0800_0000" "0x8000_0000")
    ("0x2000_0000" "0x8010_0000")
    ("led: Pin = Board::led" "port: SerialPort = serial0")
    ("GPIO::toggle(led)" "_ = Serial::send(port, 0x2E)")))

(defun read-the-clock-in-sleep (text)
  (let ((hold "        held = Native::hold_interrupts()"))
    (replace-once text hold (format nil "        _ = Ticks::now()~%~A" hold))))

(defun ask-for-the-time (text)
  (let ((head "    has_news() = bool {"))
    (replace-once text head (format nil "~A~%        _ = time_now()" head))))

(defun count-a-step (text)
  "The body of the function is a block for one processor and a single call for the other."
  (let* ((head "    count() = none ")
         (line (or (find-if (lambda (line) (starts-with head line)) (split-lines text))
                   (error "there is no function count")))
         (call (second (split-text line "-> "))))
    (replace-once text line (format nil "~A{~%        Steps::count()~@[~%        ~A~%    }~]"
                                    head call))))

;; The full clock and the plain tick run on one timer, so no program may hold both.
(defparameter *plants*
  '(("plain" "no plant")
    ("plain" "the sleep of the plain tick reads the full clock" "steps.ves" read-the-clock-in-sleep
     "chose Steps::count, and has_passed calls Ticks::now")
    ("plain" "a function that comes in after the choice asks for the time" "bare.ves"
     ask-for-the-time "chose Steps::count, and")
    ("full" "no plant")
    ("full" "the interrupt of the full clock counts a step" "ticks.ves" count-a-step
     "chose Ticks::count, and count calls Steps::count")))

(defun change-file (path change)
  (write-text path (funcall change (read-text path))))

(defun move-to-virt (text board)
  (loop for (old new) in *changes-for-virt*
        do (setf text (replace-text text old new)))

  (replace-text text "QemuVirt" board))

(defun copy-library (tree)
  (copy-file *compiler* (join-path tree "build/ves"))

  (dolist (name '("core" "stdlib" "targets" "chips" "boards"))
    (copy-folder (join-path *tree* name) (join-path tree name))))

(defun prepare-project (folder project board)
  (copy-folder (project-path "tests/two_clocks" project) folder)
  (make-folder (join-path folder "build"))

  (unless (string= board "FeatherF405")
    (dolist (name '("build.ves" "src/main.ves"))
      (change-file (join-path folder name) (lambda (text) (move-to-virt text board))))))

(defun find-first-error (printed)
  (let ((message (find "error" (read-messages printed) :key #'message-kind :test #'string=)))
    (if message
        (format nil "error[~A]: ~A" (message-code message) (message-words message))
        "no error")))

(defun judge-build (printed has-program wanted)
  "Whether the build is as it should be, and what to show of it."
  (let ((shown (find-first-error printed)))
    (cond (wanted (list (and (contains "V9002" shown) (contains wanted shown) (not has-program))
                        shown))
          (has-program (list t nil))
          (t (list nil (cut-text printed 300))))))

(defun build-planted (board runtime project file change wanted)
  (with-work-folder (work)
    (let ((tree (join-path work "tree"))
          (folder (join-path work "case")))
      (copy-library tree)
      (prepare-project folder project board)

      (when file
        (change-file (join-path tree runtime file) change))

      (let ((outcome (run-program (list (join-path tree "build/ves") folder)
                                  :seconds 60
                                  :join-errors t)))
        (judge-build (outcome-output outcome)
                     (is-file (join-path folder "build/program"))
                     wanted)))))

(defun try-plant (board runtime project file change wanted)
  "A plant whose place is gone from the library fails, and the others are still tried."
  (handler-case (build-planted board runtime project file change wanted)
    (error (fault)
      (list nil (princ-to-string fault)))))

(defun main ()
  (let ((tally (make-tally)))
    (loop for (board runtime) in *runtimes*
          do (loop for (project name file change wanted) in *plants*
                   for (is-good shown) = (try-plant board runtime project file change wanted)
                   for line = (format nil "~A, ~A, ~A~@[: ~A~]" board project name shown)
                   do (if is-good
                          (count-good tally line)
                          (count-bad tally line))))

    ;; Without a fault every line starts with ok, since callers take any other line for a fault.
    (if (and (plusp (tally-good tally)) (zerop (tally-bad tally)))
        0
        (report-tally tally "builds are as they should be"))))

(run-driver #'main :about "Plants a call of the wrong clock into the library.")
