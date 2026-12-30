;;;; Whether a case holds, by the word of what it wants.

(in-package :run-reference)

(defparameter *seconds* 20)

(defparameter *boards*
  '(("FeatherF405" "qemu-system-arm" "-M" "netduinoplus2" "-display" "none" "-monitor" "none"
     "-serial" "null" "-semihosting-config" "enable=on,target=native" "-kernel")))

(defun normalize-spaces (text)
  "The words of the text, with one space between them."
  (join-texts (split-words text) " "))

(defun list-normal-lines (text)
  (mapcar #'normalize-spaces (split-text text (string #\Newline))))

(defun is-equal-json (one other)
  (cond ((hash-table-p one)
         (and (hash-table-p other)
              (= (hash-table-count one) (hash-table-count other))
              (loop for key being the hash-keys of one using (hash-value value)
                    always (multiple-value-bind (found is-there) (gethash key other)
                             (and is-there (is-equal-json value found))))))
        ((stringp one) (and (stringp other) (string= one other)))
        ((vectorp one) (and (vectorp other)
                            (not (stringp other))
                            (= (length one) (length other))
                            (every #'is-equal-json one other)))
        ((numberp one) (and (numberp other) (= one other)))
        (t (eq one other))))

(defun judge-values (folder wanted)
  (let* ((outcome (run-program (list *compiler* "value" (join-path folder "src/main.ves"))
                               :seconds *seconds*))
         (told (outcome-output outcome))
         (trimmed (string-trim '(#\Space #\Newline) told)))
    (handler-case
        (cond ((not (is-equal-json (ves-base/json:parse-json told)
                                   (ves-base/json:parse-json wanted)))
               (format nil "gives ~A" trimmed))
              ((not (has-succeeded outcome))
               (format nil "gives its values, and ends with ~A" (find-shell-code outcome))))
      (error ()
        (format nil "gives no JSON: ~A" (cut-text trimmed 150))))))

(defun find-placed-messages (printed)
  "Each error or warning that names a line of a .ves file, as its kind, code, words and line."
  (loop for (nil kind code words nil line)
          in (find-matches
              (concatenate
               'string
               "(?m)^(error|warning)\\[(V\\d+)\\]: (.*)\\n"
               "at (?:.*?/)?((?:src/)?[\\w/]+\\.ves):(\\d+)")
              printed)
        collect (list kind code words line)))

(defun describe-messages (messages printed)
  (if messages
      (format nil "~{~A~^ / ~}"
              (loop for (nil code words line) in messages
                    repeat 3
                    collect (format nil "~A ~A: ~A" code line words)))
      (replace-text (cut-text (string-trim '(#\Space #\Newline) printed) 200)
                    (string #\Newline)
                    " / ")))

(defstruct build
  "What the compiler said and how it ended."
  outcome
  printed
  messages)

(defun judge-message (kind rest build)
  "A build that stops ends with 1, and one that only warns ends with 0."
  (destructuring-bind (code &optional (line "0") &rest others) (split-words rest)
    (declare (ignore others))

    (let* ((messages (build-messages build))
           (picked (if (string= kind "stops")
                       (find "error" messages :key #'first :test #'string=)
                       (first messages)))
           (ended (find-shell-code (build-outcome build)))
           (wanted-end (if (string= kind "stops") 1 0)))
      (cond ((not picked)
             (format nil "gives no message, exit ~D" ended))
            ((or (string/= (second picked) code)
                 (and (string/= line "0") (string/= (fourth picked) line)))
             (format nil "gives ~A" (describe-messages messages (build-printed build))))
            ((/= ended wanted-end)
             (format nil "gives its message, and ends with ~D" ended))))))

(defun has-error (build)
  (and (find "error" (build-messages build) :key #'first :test #'string=) t))

(defun judge-says (rest build)
  (unless (and (has-error build)
               (member rest (list-normal-lines (build-printed build)) :test #'string=))
    (format nil "no line of the messages says so: ~A"
            (describe-messages (build-messages build) (build-printed build)))))

(defun judge-report (kind rest folder)
  (let* ((outcome (run-program (list *compiler* "report" folder) :seconds *seconds*))
         (told (outcome-output outcome))
         (is-there (and (member rest (list-normal-lines told) :test #'string=) t)))
    (cond ((not (has-succeeded outcome))
           (format nil "ves report ends with ~A" (find-shell-code outcome)))
          ((string= kind "omits")
           (when (or is-there (string= told ""))
             "a line of the report says so"))
          ((not is-there)
           "no line of the report says so"))))

(defun decode-latin (bytes)
  (map 'string #'code-char bytes))

(defun run-case-program (kase folder)
  "The outcome of the program, run in the folder of its case."
  (let* ((target (kase-target kase))
         (board (rest (assoc target *boards* :test #'string=)))
         (start (or board
                    (and (is-linux-target target) (find-emulator target))
                    (unless (is-linux-target target)
                      (error "no emulator runs ~A" target))))
         (words (unless board (list "1" "2" "3"))))
    (run-program (append start (list (join-path folder "build/program")) words)
                 :form :bytes
                 :seconds *seconds*
                 :folder folder)))

(defun judge-printed (kind rest kase outcome)
  (let* ((output (decode-latin (outcome-output outcome)))
         (errors (decode-latin (outcome-errors outcome)))
         (printed (normalize-spaces
                   (if (assoc (kase-target kase) *boards* :test #'string=) errors output)))
         (said (string-trim '(#\Space #\Newline) errors))
         (code (find-shell-code outcome)))
    (cond ((string= kind "prints")
           (unless (and (string= printed rest) (eql code 0))
             (format nil "prints ~S, exit ~D ~A" printed code (cut-text said 100))))
          ((string= kind "logs")
           (let ((logged (normalize-spaces said)))
             (unless (and (string= logged rest) (eql code 0))
               (format nil "logs ~S, exit ~D" logged code))))
          (t
           (destructuring-bind (fault-code line) (split-words rest)
             (when (or (eql code 0)
                       (not (contains fault-code said))
                       (and (string/= line "0")
                            (not (contains (format nil ":~A" line) said))))
               (format nil "prints ~S, exit ~D ~A" printed code (cut-text said 120))))))))

(defun judge-run (kind rest kase folder)
  "A case whose program is built without a message of an error, and then asked."
  (let ((outcome (run-case-program kase folder)))
    (if (outcome-timed-out outcome)
        (format nil "the program took over ~D s" *seconds*)
        (judge-printed kind rest kase outcome))))

(defun judge-build (kind rest kase folder build)
  (cond ((member kind '("stops" "warns") :test #'string=)
         (judge-message kind rest build))
        ((string= kind "says")
         (judge-says rest build))
        ((or (not (has-succeeded (build-outcome build))) (has-error build))
         (format nil "does not build: ~A"
                 (describe-messages (build-messages build) (build-printed build))))
        ((string= kind "builds")
         (when (read-messages (build-printed build))
           (format nil "gives ~A"
                   (describe-messages (build-messages build) (build-printed build)))))
        ((member kind '("reports" "omits") :test #'string=)
         (judge-report kind rest folder))
        ((member kind '("prints" "logs" "faults") :test #'string=)
         (judge-run kind rest kase folder))
        (t
         (format nil "~A is no way to judge a case" kind))))
