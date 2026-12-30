;;;; The programs of messages.cases, and the messages that the documents quote.

(in-package :run-guide)

(defstruct kase
  name
  level
  project
  sources)

(defun add-line (kase path line)
  (let ((source (assoc path (kase-sources kase) :test #'string=)))
    (if source
        (push line (rest source))
        (setf (kase-sources kase) (append (kase-sources kase) (list (list path line)))))))

(defun start-source (kase path)
  (let ((source (assoc path (kase-sources kase) :test #'string=)))
    (if source
        (setf (rest source) nil)
        (setf (kase-sources kase) (append (kase-sources kase) (list (list path)))))))

(defun read-cases (path)
  (let ((cases nil)
        (into nil))
    (dolist (line (split-all-lines (read-text path)))
      (let ((start (find-match "\\A=== (\\w+)(?: at (\\w+))?(?: for (\\w+))?\\z" line)))
        (cond (start
               (destructuring-bind (whole name level project) start
                 (declare (ignore whole))

                 (push (make-kase :name name :level level :project project) cases))

               (setf into "src/main.ves"))
              ((starts-with "--- " line)
               (setf into (string-trim '(#\Space #\Tab) (subseq line 4)))
               (start-source (first cases) into))
              (cases
               (add-line (first cases) into line)))))

    (nreverse cases)))

(defun run-case (kase folder)
  "What the compiler says on the case."
  (loop for (path . lines) in (kase-sources kase)
        do (write-text (join-path folder path)
                       (format nil "~A~%" (trim-line-ends (join-lines (reverse lines))))))

  (unless (assoc "build.ves" (kase-sources kase) :test #'string=)
    (write-text (join-path folder "build.ves")
                (format nil "~A~%"
                        (trim-line-ends (make-build-file (or (kase-project kase) "board")
                                                         (kase-level kase))))))

  (make-folder (join-path folder "build"))

  (answer-said (compile-project *compiler* folder)))

(defun run-cases (cases part work)
  "What is said on each chosen case, as its name and the text."
  (let ((chosen (remove-if-not (lambda (kase)
                                 (or (null part) (contains part (kase-name kase))))
                               cases)))
    (run-jobs (lambda (pair)
                (cons (kase-name (second pair)) (run-case (second pair) (first pair))))
              (loop for kase in chosen
                    for number from 0
                    collect (list (join-path work (format nil "case_~D" number)) kase)))))

(defun find-code-of-name (name)
  (first (split-text name "_")))

(defun list-runs (code said)
  (loop for (name . text) in (remove-duplicates said :key #'first :test #'string=)
        when (string= (find-code-of-name name) code)
          collect text))

(defun is-quoted-by (text runs)
  (some (lambda (run)
          (contains (format nil "~%~A~%" text) (format nil "~%~A" run)))
        runs))

(defun print-missing (promise runs is-verbose)
  (print-line "FAIL ~A:~D promises ~A"
              (promise-document promise)
              (promise-number promise)
              (first (split-all-lines (promise-text promise))))
  (print-line "     gives ~{~A~^ and ~}"
              (if runs
                  (mapcar #'describe-answer runs)
                  (list "no case in messages.cases")))

  (when is-verbose
    (print-line (join-lines runs))))

(defun check-promises (promises said part is-verbose)
  "The count of the messages that were looked for, and of those that no case gives."
  (let ((checked 0)
        (missing 0))
    (dolist (promise promises)
      (let ((runs (list-runs (promise-code promise) said)))
        (when (or (null part) runs)
          (incf checked)

          (unless (is-quoted-by (promise-text promise) runs)
            (incf missing)
            (print-missing promise runs is-verbose)))))

    (values checked missing)))

(defun report-spare (cases promises unused part)
  "Whether the table or the cases hold what no document has. A part of a name leaves this out."
  (let* ((needed (mapcar #'promise-code promises))
         (spare (loop for kase in cases
                      unless (member (find-code-of-name (kase-name kase)) needed :test #'string=)
                        collect (kase-name kase))))
    (unless part
      (when unused
        (print-line "FAIL listings.txt names listings that no file holds: ~{~A~^, ~}" unused))

      (when spare
        (print-line "FAIL messages.cases holds cases that no file quotes: ~{~A~^, ~}" spare))

      (and (or unused spare) t))))
