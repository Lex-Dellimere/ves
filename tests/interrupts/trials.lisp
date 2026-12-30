;;;; Runs the trials of one test side by side, keeps the wrong programs and sums up.

(defpackage :interrupts-trials
  (:use :cl :ves-base)
  (:export #:trial #:make-trial #:trial-name #:trial-clock #:trial-drawn
           #:result #:make-result #:result-complaint #:result-detail
           #:suite #:make-suite #:suite-name #:run-suite))

(in-package :interrupts-trials)

(defparameter *most-shown* 6)

(defstruct trial
  "One program of a test: its name, where it runs in words, the clock of its board if one
interrupts it at a period, and what was drawn for it."
  name
  place
  clock
  drawn)

(defstruct result
  "What is wrong with a program, or NIL, how much the program saw of what the test counts, and
what else the test wants to know of a run."
  complaint
  (count 0)
  detail)

(defstruct suite
  "The function list-trials gets the first seed, the count and the boards. The function judge gets
a trial, the compiler and an empty folder and gives a result. The summary takes the programs that
are right, all programs and the sum of their counts."
  name
  default-count
  list-trials
  judge
  summary
  ;; Gets all results, prints what it has to say of them and gives a complaint or NIL.
  (judge-whole (constantly nil))
  ;; Which boards the test can use, and the line that says so when it gets no such board.
  (takes (constantly t))
  refusal)

(defstruct run-settings
  compiler
  keep)

(defun keep-program (suite trial folder keep)
  (copy-folder folder
               (join-path keep (format nil "~a_~a"
                                       (suite-name suite)
                                       (substitute #\_ #\Space (trial-name trial))))))

(defun name-complaint (trial complaint)
  (format nil "~a on ~a: ~a" (trial-name trial) (trial-place trial) complaint))

(defun try-trial (suite trial settings)
  (with-work-folder (folder)
    (let ((result (funcall (suite-judge suite) trial (run-settings-compiler settings) folder)))
      (when (result-complaint result)
        (when (run-settings-keep settings)
          (keep-program suite trial folder (run-settings-keep settings)))

        (setf (result-complaint result) (name-complaint trial (result-complaint result))))

      result)))

(defun describe-broken-trial (trial fault)
  (make-result :complaint (name-complaint trial (fault-message fault))))

(defun print-complaint (complaint)
  (print-line "FAIL ~a" complaint))

(defun report-results (suite results)
  "Prints what is wrong and one line that sums up. True when nothing is wrong."
  (let ((complaints (remove nil (mapcar #'result-complaint results))))
    (loop for complaint in complaints
          repeat *most-shown*
          do (print-complaint complaint))

    (let ((whole-complaint (funcall (suite-judge-whole suite) results)))
      (when whole-complaint
        (print-complaint whole-complaint))

      (print-line (suite-summary suite)
                  (- (length results) (length complaints))
                  (length results)
                  (reduce #'+ results :key #'result-count))

      (and results (null complaints) (null whole-complaint)))))

(defun run-suite (suite &key first count minutes keep compiler boards)
  "Gives :right, :wrong, or :skipped when the test takes none of the boards."
  (let ((taken-boards (remove-if-not (suite-takes suite) boards)))
    (if (null taken-boards)
        (progn
          (print-line "~a" (suite-refusal suite))

          :skipped)
        (let* ((settings (make-run-settings :compiler compiler :keep keep))
               (trials (funcall (suite-list-trials suite)
                                first
                                (or count (suite-default-count suite))
                                taken-boards))
               (results (run-jobs (lambda (trial) (try-trial suite trial settings))
                                  trials
                                  :minutes minutes
                                  :on-fault #'describe-broken-trial)))
          (if (report-results suite results)
              :right
              :wrong)))))
