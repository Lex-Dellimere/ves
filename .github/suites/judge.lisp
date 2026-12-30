;;;; Runs one suite, decides whether it passed and reports it.

(in-package :run-suites)

(defstruct settings
  logs
  summary
  environment)

(defstruct attempt
  lines
  is-passed)

(defun has-failure (lines)
  "Whether a line names a failure."
  (some (lambda (line) (or (starts-with "FAIL" line) (starts-with "Traceback" line)))
        lines))

(defun list-wanted-lines (suite lines)
  (remove-if-not (lambda (line) (find-match (suite-wanted suite) line)) lines))

(defun run-once (suite settings log)
  "A suite passes when it ends with 0, names no failure and prints the wanted line."
  (let* ((words (append (list "timeout" "-k" "10" (format nil "~Dm" (suite-minutes suite)))
                        (suite-command suite)))
         (outcome (run-program words
                               :folder (project-path)
                               :environment (append (suite-environment suite)
                                                    (settings-environment settings))
                               :join-errors t))
         (lines (split-lines (outcome-output outcome))))
    (write-text log (outcome-output outcome))

    (make-attempt :lines lines
                  :is-passed (and (eql (outcome-code outcome) 0)
                                  (not (has-failure lines))
                                  (not (null (list-wanted-lines suite lines)))))))

(defun show-failure (suite lines)
  "The last lines that say something else than that a case is right."
  (let* ((told (remove-if (lambda (line)
                            (or (starts-with "ok" line) (starts-with "good" line)))
                          lines))
         (last-told (last told 60)))
    (print-line "::group::~A" (suite-name suite))

    (dolist (line last-told)
      (print-line "~A" (cut-text line 400)))

    (print-line "::endgroup::")))

(defun report-suite (suite settings verdict seconds lines)
  (let ((ending (first (last (list-wanted-lines suite lines)))))
    (print-line "~22A ~7A ~4D s  ~A"
                (suite-name suite) verdict seconds (cut-text (or ending "") 120))

    (append-text (settings-summary settings)
                 (format nil "| ~A | ~A | ~D s |~%" (suite-name suite) verdict seconds))))

(defun run-suite (suite settings)
  "Runs the suite until it passes or has used its tries. Returns whether it passed."
  (let* ((log (join-path (settings-logs settings) (format nil "~A.txt" (suite-name suite))))
         (started (get-universal-time))
         (try 0)
         (attempt nil))
    (loop while (< try (suite-tries suite))
          do (incf try)
             (setf attempt (run-once suite settings log))

          until (attempt-is-passed attempt)
          do (copy-file log (join-path (settings-logs settings)
                                       (format nil "~A.failed_~D.txt" (suite-name suite) try))))

    (let ((is-passed (attempt-is-passed attempt))
          (lines (attempt-lines attempt)))
      (report-suite suite
                    settings
                    (cond ((not is-passed) "FAILED")
                          ((> try 1) (format nil "try ~D" try))
                          (t "passed"))
                    (- (get-universal-time) started)
                    lines)

      (unless is-passed
        (show-failure suite lines))

      is-passed)))
