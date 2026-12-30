;;;; A project in a folder of its own, with an editor that has it open.

(defpackage :workspace
  (:use :cl :ves-base :ves-base/json :checks :parts :text-places :editor)
  (:export #:workspace #:make-workspace #:workspace-folder #:workspace-editor
           #:*main* #:read-source #:copy-project #:make-files #:with-workspace
           #:locate #:open-file #:shown-text #:write-file #:show-text
           #:find-place #:ask-at #:ask-file #:ask-fixes #:hover-text
           #:list-shown #:list-told #:list-first-lines
           #:check-main #:run-ves #:list-refusals))

(in-package :workspace)

(defparameter *main* "src/main.ves")
(defparameter *here* (this-folder))

(defstruct workspace
  folder
  editor)

(defun locate (workspace &optional (name *main*))
  (join-path (workspace-folder workspace) name))

;;; Files

(defun read-source (name &rest words)
  "A program of sources/ with words replaced, which all have to stand there."
  (loop with text = (read-text (join-path *here* "sources" name))
        for (old new) on words by #'cddr
        do (unless (contains old text)
             (error "~S does not stand in ~A" old name))

           (setf text (replace-text text old new))
        finally (return text)))

(defun copy-project (name)
  "A copy of a folder in projects/. Gives its path."
  (copy-folder (join-path *here* "projects" name) (join-path *work-folder* "project"))
  (join-path *work-folder* "project"))

(defun make-files (&rest names-and-texts)
  "A folder with these files. Gives its path."
  (let ((folder (join-path *work-folder* "project")))
    (loop for (name text) on names-and-texts by #'cddr
          do (write-text (join-path folder name) text))

    folder))

(defun write-file (workspace text &optional (name *main*))
  "Writes to the disk. The editor does not hear of it."
  (write-text (locate workspace name) text))

(defun open-file (workspace &key (name *main*) text)
  "Gives the text."
  (if text
      (open-text (workspace-editor workspace) (locate workspace name) text)
      (open-text (workspace-editor workspace) (locate workspace name))))

(defun shown-text (workspace &optional (name *main*))
  (read-text-of (workspace-editor workspace) (locate workspace name)))

(defun check-main (workspace)
  "Waits until the newest text is checked. Gives the notices that came."
  (settle (workspace-editor workspace) (locate workspace)))

(defun show-text (workspace text &optional (name *main*))
  "Puts the text into the editor and waits until it is checked. Gives the notices that came."
  (set-text (workspace-editor workspace) (locate workspace name) text)
  (settle (workspace-editor workspace) (locate workspace name)))

(defun call-with-workspace (function folder options editor-options)
  (apply #'call-with-new-editor
         (lambda (editor)
           (let ((workspace (make-workspace :folder folder :editor editor)))
             (apply #'start-session editor folder options)
             (funcall function workspace)))
         editor-options))

(defun call-with-new-editor (function &rest options)
  (destructuring-bind (&key front (ends-well t)) options
    (with-editor (editor :front front :ends-well ends-well)
      (funcall function editor))))

(defmacro with-workspace ((workspace folder &key session editor) &body body)
  "Binds a folder that an editor has as its project. No file is open yet. Session holds options of
start-session, and editor those of with-editor."
  `(call-with-workspace (lambda (,workspace) ,@body) ,folder (list ,@session) (list ,@editor)))

;;; Questions

(defun find-place (workspace mark &optional (name *main*))
  "The parameters of a request at the ^ of the mark."
  (add-fields (make-file-item (locate workspace name))
              "position" (find-mark (shown-text workspace name) mark)))

(defun ask-at (workspace method mark &key (name *main*) more)
  "The answer to textDocument/METHOD at a mark. More holds names and values of other parameters."
  (request (workspace-editor workspace)
           (format nil "textDocument/~A" method)
           (apply #'add-fields (find-place workspace mark name) more)))

(defun ask-file (workspace method &key (name *main*) more (seconds 20))
  "The answer to a method on a whole file."
  (request (workspace-editor workspace)
           method
           (apply #'add-fields (make-file-item (locate workspace name)) more)
           :seconds seconds))

(defun hover-text (workspace mark &optional (name *main*))
  "The description of what stands at a mark, or an empty text."
  (let ((answer (ask-at workspace "hover" mark :name name)))
    (if answer
        (read-field answer "contents" "value")
        "")))

(defun ask-fixes (workspace range &optional (name *main*))
  "The actions that the service offers in a range, as a list."
  (coerce (or (ask-file workspace "textDocument/codeAction"
                        :name name
                        :more (list "range" range
                                    "context" (make-json-object "diagnostics" #())))
              #())
          'list))

;;; Messages

(defun list-shown (workspace notices &optional (name *main*))
  "The messages on the file in the last notice that has some or none for it."
  (let ((told (find (make-uri (locate workspace name))
                    (list-notes notices "textDocument/publishDiagnostics")
                    :key (lambda (params) (read-field params "uri"))
                    :test #'string=
                    :from-end t)))
    (if told
        (coerce (read-field told "diagnostics") 'list)
        '())))

(defun list-told (notices)
  "The messages of each notice, as a list for each."
  (loop for params in (list-notes notices "textDocument/publishDiagnostics")
        collect (coerce (read-field params "diagnostics") 'list)))

(defun list-first-lines (notices)
  "The first line of each message on any file, from the last notice for that file."
  (let ((shown (make-hash-table :test 'equal)))
    (dolist (params (list-notes notices "textDocument/publishDiagnostics"))
      (setf (gethash (read-field params "uri") shown)
            (loop for message across (read-field params "diagnostics")
                  collect (first (split-lines (read-field message "message"))))))

    (loop for lines being the hash-values of shown
          append lines)))

(defun run-ves (&rest words)
  "The outcome of the compiler with these words."
  (run-program (cons (find-compiler) words) :seconds 60))

(defun list-refusals (workspace &key (kinds '("error[" "warning[")))
  "The lines of these kinds that ves check gives for what is on the disk."
  (let ((outcome (run-ves "check" (workspace-folder workspace))))
    (remove-if-not (lambda (line)
                     (some (lambda (kind) (starts-with kind line)) kinds))
                   (append (split-lines (outcome-errors outcome))
                           (split-lines (outcome-output outcome))))))
