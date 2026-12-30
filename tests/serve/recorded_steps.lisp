;;;; Sessions of an editor that are kept in sessions/: a project, and steps with their answers.

(defpackage :recorded-steps
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace)
  (:export #:list-sessions #:read-session #:run-session #:write-session #:describe-step))

(in-package :recorded-steps)

(defparameter *sessions* (join-path (this-folder) "sessions"))

(defparameter *methods*
  '(("symbols" . "workspace/symbol")
    ("incomingCalls" . "callHierarchy/incomingCalls")
    ("outgoingCalls" . "callHierarchy/outgoingCalls")
    ("tips" . "ves/tips")
    ("figures" . "ves/figures")
    ("rows" . "ves/rows")
    ("intermediate" . "ves/intermediate"))
  "Kinds of steps whose method is not textDocument/KIND.")

(defun name-session-file (name)
  (join-path *sessions* (format nil "~A.json" name)))

(defun list-sessions ()
  (loop for file in (list-files *sessions* :pattern "*.json")
        collect (base-name file ".json")))

(defun read-session (name)
  "An object with a project and its steps."
  (parse-json (read-text (name-session-file name))))

(defun write-session (name project steps)
  (write-text (name-session-file name)
              (format nil "{\"project\": ~A, \"steps\": [~%~{~A~^,~%~}~%]}~%"
                      (print-json project)
                      (map 'list #'print-json steps))))

;;; What a step asks

(defun find-method-of (kind)
  (or (cdr (assoc kind *methods* :test #'string=))
      (format nil "textDocument/~A" kind)))

(defun make-params-of-kind (kind position)
  "The parameters that a kind of step needs beside its file and its position."
  (cond ((string= kind "references")
         (list "context" (make-json-object "includeDeclaration" t)))
        ((string= kind "inlayHint")
         (list "range" (make-line-range 0 100000)))
        ((string= kind "codeAction")
         (list "range" (make-range position position)
               "context" (make-json-object "diagnostics" #())))
        (t '())))

(defun make-params (workspace step)
  (let ((name (find-json step "file"))
        (mark (find-json step "at"))
        (new-name (find-json step "name"))
        (level (find-json step "level")))
    (if name
        (let ((position (and mark
                             (find-mark (shown-text workspace name) mark))))
          (apply #'add-fields
                 (make-file-item (locate workspace name))
                 (append (and mark (list "position" position))
                         (make-params-of-kind (read-field step "ask") position)
                         (and new-name (list "newName" new-name))
                         (and level (list "level" level)))))
        (make-json-object "query" (read-field step "query")))))

(defun ask-for-calls (workspace kind params)
  "The calls of the first item at the place."
  (let ((items (request (workspace-editor workspace) "textDocument/prepareCallHierarchy" params)))
    (request (workspace-editor workspace)
             (find-method-of kind)
             (make-json-object "item" (aref items 0)))))

;;; What is kept of an answer

(defun keep-own-symbols (workspace answer)
  (remove-if-not (lambda (symbol)
                   (contains (workspace-folder workspace) (read-field symbol "location" "uri")))
                 answer))

(defun describe-item (item)
  (join-texts (loop for name in '("label" "sortText" "insertText" "detail")
                    collect (or (find-json item name) ""))
              " | "))

(defun keep-wanted-labels (items wanted)
  (sort (remove-if-not (lambda (label)
                         (find label wanted :test #'string=))
                       (map 'vector (lambda (item) (read-field item "label")) items))
        #'string<))

(defun keep-of-completion (answer wanted)
  "The first twelve items in their order, or the labels that are wanted."
  (let ((items (stable-sort (copy-seq (read-field answer "items")) #'string<
                            :key (lambda (item) (read-field item "sortText")))))
    (if wanted
        (keep-wanted-labels items wanted)
        (add-fields answer
                    "items"
                    (map 'vector #'describe-item (subseq items 0 (min 12 (length items))))))))

(defun ask-step (workspace step)
  (let* ((kind (read-field step "ask"))
         (params (make-params workspace step))
         (answer (if (member kind '("incomingCalls" "outgoingCalls") :test #'string=)
                     (ask-for-calls workspace kind params)
                     (request (workspace-editor workspace) (find-method-of kind) params)))
         (kept (cond ((string= kind "symbols") (keep-own-symbols workspace answer))
                     ((string= kind "completion")
                      (keep-of-completion answer (find-json step "only")))
                     (t answer)))
         (words (find-json step "has")))
    (if words
        (and (contains words (print-json kept)) t)
        kept)))

;;; Other steps

(defun edit-file (workspace name old new)
  "Replaces the first place of the old words, as somebody who types."
  (let* ((text (shown-text workspace name))
         (start (search old text))
         (end (+ start (length old))))
    (change-text (workspace-editor workspace)
                 (locate workspace name)
                 (join-texts (list (subseq text 0 start) new (subseq text end)))
                 (make-json-object "range" (make-range (find-position text start)
                                                       (find-position text end))
                                   "text" new))))

(defun note-shown (notices shown)
  "Keeps the newest messages on each file."
  (dolist (params (list-notes notices "textDocument/publishDiagnostics"))
    (setf (gethash (read-field params "uri") shown)
          (read-field params "diagnostics"))))

(defun list-files-with-messages (shown)
  "An object with the messages on each file that has some, sorted by file."
  (let ((names (sort (loop for name being the hash-keys of shown using (hash-value messages)
                           when (plusp (length messages))
                             collect name)
                     #'string<)))
    (apply #'make-json-object
           (loop for name in names
                 collect name
                 collect (gethash name shown)))))

(defun run-step (workspace step shown)
  "Gives the answer, or NIL when the step has none."
  (cond ((find-json step "open")
         (open-file workspace :name (read-field step "open"))
         nil)
        ((find-json step "edit")
         (edit-file workspace
                    (read-field step "edit")
                    (read-field step "find")
                    (read-field step "put"))
         nil)
        ((find-json step "settle")
         (note-shown (settle (workspace-editor workspace)
                             (locate workspace (read-field step "settle")))
                     shown)
         (list-files-with-messages shown))
        (t (ask-step workspace step))))

;;; Answers without what differs from one computer to another

(defun hide-places (answer)
  "The library changes often, so an answer keeps its files there and drops the lines."
  (cond ((simple-vector-p answer) (map 'vector #'hide-places answer))
        ((not (hash-table-p answer)) answer)
        (t
         (let ((is-of-library (starts-with "file:///VES/" (princ-to-string
                                                           (find-json answer "uri")))))
           (apply #'make-json-object
                  (loop for name being the hash-keys of answer using (hash-value value)
                        unless (and is-of-library (contains "ange" name))
                          collect name
                          and collect (if is-of-library value (hide-places value))))))))

(defun clean-answer (workspace answer)
  (let ((library (folder-of (folder-of (find-compiler)))))
    (hide-places
     (parse-json (replace-text (replace-text (print-json (or answer 'null))
                                             (workspace-folder workspace)
                                             "/PROJECT")
                               library
                               "/VES")))))

(defun run-session (session function)
  "Calls the function with each step and the answer that comes now, in their order."
  (with-workspace (workspace (copy-project (read-field session "project")))
    (loop with shown = (make-hash-table :test 'equal)
          for step across (read-field session "steps")
          do (funcall function step
                      (clean-answer workspace (run-step workspace step shown))))))

(defun describe-step (step)
  "The step without its answer."
  (print-json (apply #'make-json-object
                     (loop for name being the hash-keys of step using (hash-value value)
                           unless (string= name "answer")
                             collect name
                             and collect value))))
