;;;; Runs the parts of a test: each function of a package whose name begins with test. Those that
;;;; begin with board-test take the name of a board and run once for each emulated board, and those
;;;; with pico-test once for each simulated Pico.

(defpackage :parts
  (:use :cl :ves-base)
  (:export #:*work-folder* #:skip-part #:run-parts #:play-part))

(in-package :parts)

(defparameter *boards*
  '(("BOARD-TEST-" "QemuVirt" "QemuVirt64" "FeatherF405" "QemuPC")
    ("PICO-TEST-" "Pico" "Pico2"))
  "The beginning of a name, and the boards that such a function takes.")

(defvar *work-folder* nil "An empty folder, for the part that runs in this thread.")

(defstruct part
  name
  action)

(defun cut-name (prefix symbol)
  (string-downcase (subseq (symbol-name symbol) (length prefix))))

(defun make-board-parts (symbol prefix boards)
  (loop for board in boards
        collect (let ((board board))
                  (make-part :name (format nil "~A on ~A" (cut-name prefix symbol) board)
                             :action (lambda ()
                                       (funcall symbol board))))))

(defun find-boards (symbol)
  "The row of *boards* whose beginning the name has, or NIL."
  (find-if (lambda (row)
             (starts-with (first row) (symbol-name symbol)))
           *boards*))

(defun make-parts (symbol)
  "The parts that the symbol stands for, or none."
  (cond ((not (fboundp symbol)) '())
        ((find-boards symbol)
         (destructuring-bind (prefix . boards) (find-boards symbol)
           (make-board-parts symbol prefix boards)))
        ((starts-with "TEST-" (symbol-name symbol))
         (list (make-part :name (cut-name "TEST-" symbol) :action symbol)))))

(defun list-parts (packages)
  "The parts of all packages, sorted by name."
  (sort (loop for package in packages
              append (loop for symbol being the present-symbols of package
                           append (make-parts symbol)))
        #'string< :key #'part-name))

(defun choose-parts (parts words)
  "The parts whose name holds one of the words, or all when there are no words."
  (flet ((is-wanted (part)
           (some (lambda (word)
                   (contains word (part-name part)))
                 words)))
    (if words
        (remove-if-not #'is-wanted parts)
        parts)))

(defun skip-part (reason)
  "Ends the part that runs, which then counts neither as good nor as bad."
  (throw 'skipped reason))

(defun play-part (packages name folder)
  "Runs the action of one part here. The folder is its work folder, and stays."
  (let ((part (find name (list-parts packages) :key #'part-name :test #'string=))
        (*work-folder* folder))
    (unless part
      (error "there is no part ~A" name))

    (funcall (part-action part))))

(defun do-part (part play)
  "NIL when the part holds, or the reason why it was left out. What is wrong is a fault."
  (catch 'skipped
    (with-work-folder (folder)
      (let ((*work-folder* folder))
        (if play
            (funcall play (part-name part))
            (funcall (part-action part)))))

    nil))

(defun run-parts (packages words &key jobs play)
  "Runs the parts side by side, prints a line for each, and gives the exit code. Play is a function
that gets the name of a part and runs it in place of its action."
  (let ((tally (make-tally)))
    (run-jobs (lambda (part)
                (let ((reason (do-part part play)))
                  (if reason
                      (print-line "skipped ~A, since ~A" (part-name part) reason)
                      (count-good tally (part-name part)))))
              (choose-parts (list-parts packages) words)
              :jobs jobs
              :on-fault (lambda (part fault)
                          (count-bad tally (format nil "~A ~A"
                                                   (part-name part) (describe-fault fault)))))

    (report-tally tally "parts hold")))
