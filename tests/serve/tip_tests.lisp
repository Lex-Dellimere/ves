;;;; Tips for a program that is right, each tried on the project before the service gives it.

(defpackage :tip-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :processes :text-places :editor :workspace))

(in-package :tip-tests)

(defparameter *tips* "src/tools/tips.ves")

(defparameter *sentences*
  '("Nothing changes twice, so it needs no var."
    "Nothing changes reading, so it needs no copy."
    "Nothing changes other, so it needs no change."
    "This row is never reached, because the value is 0..15."
    #.(format nil "This as is checked each time it runs. clamp needs no check, ~
                   and stops at the ends of u8 where as ends the program.")
    #.(format nil "This index is checked each time it runs. min needs no check, ~
                   and takes item 7 where a larger index ends the program.")
    "All 2 calls give 12 for factor."))

(defun ask-tips (workspace)
  (coerce (ask-file workspace "ves/tips" :name *tips* :seconds 60) 'list))

(defun is-about-check (tip)
  (contains "checked" (read-field tip "sentence")))

(defun check-tip (tip text)
  "The program may not grow, and a check that costs time has to go away."
  (let ((measure (read-field tip (if (is-about-check tip) "checks" "program"))))
    (check-that "it saves something"
                (funcall (if (is-about-check tip) #'< #'<=)
                         (read-field measure "after")
                         (read-field measure "before"))))

  (check-that "it names its source" (read-field tip "source"))
  (check-parts text (read-field tip "before"))
  (check-that "it changes the text"
              (not (is-same (read-field tip "before") (read-field tip "after")))))

(defun apply-tip (text tip)
  (let ((changes (read-field tip "edit" "changes")))
    (check-same "the count of files" (hash-table-count changes) 1)
    (apply-edits text (loop for edits being the hash-values of changes return edits))))

(defun test-tips-of-a-file ()
  "None but the last is left once the others are taken."
  (with-workspace (workspace (copy-project "tips"))
    (let* ((text (open-file workspace :name *tips*))
           (tips (ask-tips workspace)))
      (check-same "the tips" (read-fields tips "sentence") *sentences*)
      (check-each (lambda (tip) (check-tip tip text))
                  tips
                  :name (lambda (tip) (read-field tip "sentence")))

      (set-text (workspace-editor workspace)
                (locate workspace *tips*)
                (reduce #'apply-tip (reverse (butlast tips)) :initial-value text))
      (check-same "the tips that are left"
                  (read-fields (ask-tips workspace) "sentence")
                  (last *sentences*)))))

(defun test-rows-that-are-reached ()
  (with-workspace (workspace (copy-project "tips"))
    (open-file workspace :name *tips*)

    (let ((rows (read-field (request (workspace-editor workspace)
                                     "ves/rows"
                                     (find-place workspace "when ^part {" *tips*))
                            "rows")))
      (check-same "the rows"
                  (map 'list
                       (lambda (row)
                         (list (read-field row "pattern") (read-field row "reached")))
                       rows)
                  '(("0..7" t) ("100..200" nil) ("_" t))))))

;;; Tips as messages

(defun is-about-file (message path)
  (and (is-note message "textDocument/publishDiagnostics")
       (string= (read-field message "params" "uri") (make-uri path))))

(defun count-tips (message)
  (count "tip" (read-field message "params" "diagnostics")
         :key (lambda (told) (find-json told "code"))
         :test #'equal))

(defun list-tip-counts (workspace wanted)
  "How many tips each message on the file has, until one has as many as wanted."
  (loop with end = (+ (get-internal-real-time) (* 60 internal-time-units-per-second))
        for message = (read-message (workspace-editor workspace) :seconds 30)
        while (and message (< (get-internal-real-time) end))
        when (is-about-file message (locate workspace *tips*))
          collect (count-tips message) into counts
          and when (>= (count-tips message) wanted)
                return counts
        finally (return counts)))

(defun test-tips-come-one-by-one ()
  (with-workspace (workspace (copy-project "tips") :session (:tips t))
    (open-file workspace :name *tips*)

    (let ((counts (list-tip-counts workspace (length *sentences*))))
      (check-same "the last count" (first (last counts)) (length *sentences*))
      (check-that (format nil "the counts grow: ~A" counts) (apply #'<= counts))
      (check-that (format nil "the tips come in four steps or more: ~A" counts)
                  (>= (length (remove-duplicates (remove 0 counts))) 4)))))

;;; Questions about a large project while its tips are tried

(defparameter *lookup* "ves/check/naming/lookup.ves")
(defparameter *open-files* (list "ves/check/looping/loops.ves" *lookup* "tools/lsp/service.ves"))

(defun copy-compiler-source ()
  (let ((folder (join-path *work-folder* "project")))
    (dolist (part '("ves" "tools"))
      (copy-folder (project-path part) (join-path folder part)))

    (copy-file (project-path "build.ves") (join-path folder "build.ves"))

    folder))

(defmacro with-compiler-source ((workspace) &body body)
  "Binds a copy of the source of the compiler, with the work on tips switched on."
  `(with-workspace (,workspace (copy-compiler-source)
                    :session (:tips :unsaid)
                    :editor (:ends-well nil))
     (dolist (name *open-files*)
       (open-file ,workspace :name name))

     ,@body))

(defun has-lasting-child (editor)
  "Whether a check has run for a moment, which begins once the service is left alone."
  (loop repeat 10
        always (list-children (editor-id editor))
        do (sleep 0.03)))

(defun test-uses-while-tips-are-tried ()
  (with-compiler-source (workspace)
    (let ((editor (workspace-editor workspace)))
      (settle editor (locate workspace *lookup*))
      (sleep 1.2)
      (check-that "a check for tips runs"
                  (await (lambda () (has-lasting-child editor)) :seconds 20))

      (let* ((began (get-internal-real-time))
             (uses (ask-at workspace "references" (format nil "~%    module^_of(")
                           :name *lookup*
                           :more (list "context" (make-json-object "includeDeclaration" nil))))
             (seconds (/ (- (get-internal-real-time) began) internal-time-units-per-second)))
        (check-that "there are more than five uses" (> (length uses) 5))
        (check-that (format nil "the answer comes within 0.8 s, here ~,2F s" seconds)
                    (< seconds 0.8))))))

(defun rank-name (name)
  (cond ((string-equal name "add") 0)
        ((starts-with "add" (string-downcase name)) 1)
        (t 2)))

(defun test-order-of-found-names ()
  "The name itself comes first, then names that begin with it, then the others."
  (with-compiler-source (workspace)
    (let ((ranks (mapcar #'rank-name
                         (read-fields (request (workspace-editor workspace)
                                               "workspace/symbol"
                                               (make-json-object "query" "add"))
                                      "name"))))
      (check-that "the order holds" (apply #'<= ranks))
      (check-that "more than five have the name itself" (> (count 0 ranks) 5)))))
