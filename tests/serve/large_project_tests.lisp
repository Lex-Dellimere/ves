;;;; The source of the compiler in an editor, and how long the answers about it take.

(defpackage :large-project-tests
  (:use :cl :ves-base :ves-base/json :checks :processes :text-places :editor :workspace))

(in-package :large-project-tests)

(defparameter *scope* "ves/check/naming/scope.ves")
(defparameter *row-above* (format nil "        kept.previous = work.scope.head~%"))
(defconstant +ticks-in-second+ 100 "Of the times in /proc.")

(defun find-compiler-source ()
  "The project to which the compiler belongs."
  (folder-of (folder-of (find-compiler))))

(defmacro with-scope ((workspace) &body body)
  "Binds the source of the compiler, with one of its files open."
  `(with-workspace (,workspace (find-compiler-source))
     (open-file ,workspace :name *scope*)
     ,@body))

;;; Times

(defconstant +steady-clock+ 1 "The clock of Linux that nobody sets.")

(defun read-seconds ()
  "The clock of Lisp itself goes in steps of 4 ms."
  (multiple-value-bind (seconds nanoseconds) (sb-unix:clock-gettime +steady-clock+)
    (+ seconds (/ nanoseconds 1d9))))

(defun measure-seconds (function)
  "Gives the seconds, and what the function gives."
  (let* ((began (read-seconds))
         (result (funcall function)))
    (values (- (read-seconds) began) result)))

(defun describe-times (seconds)
  (let ((sorted (sort (copy-list seconds) #'<)))
    (format nil "~,1F ms in the middle, ~,1F ms for 95 of 100"
            (* 1000 (nth (floor (length sorted) 2) sorted))
            (* 1000 (nth (floor (* 95 (length sorted)) 100) sorted)))))

(defun read-processor-seconds (process)
  "What the process and its ended children have used."
  (/ (reduce #'+ (subseq (read-state process) 11 15) :key #'parse-integer)
     +ticks-in-second+))

;;; The tests

(defun test-source-of-the-compiler-has-no-messages ()
  (with-scope (workspace)
    (let ((notices (settle (workspace-editor workspace) (locate workspace *scope*))))
      (check-same "messages" (apply #'append (list-told notices)) '()))))

(defun test-uses-in-a-large-project ()
  (with-scope (workspace)
    (let ((uses (ask-at workspace "references"
                        (if (contains "Scope::term_of" (shown-text workspace *scope*))
                            "Scope::^term_of"
                            "    ^term_of(")
                        :name *scope*
                        :more (list "context" (make-json-object "includeDeclaration" t)))))
      (check-that "there are five uses or more" (>= (length uses) 5))
      (check-that "they stand in two files or more"
                  (>= (length (remove-duplicates (read-fields uses "uri") :test #'string=)) 2)))))

(defun is-start-of-word (text offset)
  (and (alpha-char-p (char text offset))
       (plusp offset)
       (not (alphanumericp (char text (1- offset))))))

(defun list-hover-times (workspace)
  "The seconds of a hundred descriptions of words anywhere in the file."
  (let* ((text (shown-text workspace *scope*))
         (chance (make-chance 3))
         (offsets (loop for offset below (length text)
                        when (is-start-of-word text offset)
                          collect offset)))
    (loop repeat 100
          for position = (find-position text (choose chance offsets))
          collect (measure-seconds
                   (lambda ()
                     (ask-file workspace "textDocument/hover"
                               :name *scope*
                               :more (list "position" position)))))))

(defun has-messages-on (notices version)
  "Whether there are messages on this version of the text."
  (some (lambda (params)
          (and (eql (find-json params "version") version)
               (plusp (length (read-field params "diagnostics")))))
        (list-notes notices "textDocument/publishDiagnostics")))

(defun await-messages (workspace)
  "Waits for the messages on the newest text."
  (let* ((editor (workspace-editor workspace))
         (version (gethash (locate workspace *scope*) (editor-versions editor))))
    (loop until (has-messages-on (editor-notices editor) version)
          do (take-message editor))))

(defun type-and-complete (workspace text spaces)
  "Types a value with a dot and asks what may follow. Gives the seconds until the offers come and
until the messages come."
  (let* ((start (+ (search *row-above* text) (length *row-above*)))
         (typed (format nil "        kept.~A~%" (make-string spaces :initial-element #\Space)))
         (changed (join-texts (list (subseq text 0 start) typed (subseq text start))))
         (position (find-position changed (+ start (length "        kept."))))
         (began (read-seconds)))
    (set-text (workspace-editor workspace) (locate workspace *scope*) changed)

    (let* ((offers (read-field (ask-file workspace "textDocument/completion"
                                         :name *scope*
                                         :more (list "position" position))
                               "items"))
           (completed (- (read-seconds) began)))
      (check-that "the field previous is offered"
                  (member "previous" (read-fields offers "label") :test #'string=))
      (await-messages workspace)

      (prog1 (list completed (- (read-seconds) began))
        (settle (workspace-editor workspace) (locate workspace *scope*))))))

(defun test-writing-in-a-large-project ()
  (with-scope (workspace)
    (let* ((editor (workspace-editor workspace))
           (text (shown-text workspace *scope*))
           (hovers (progn
                     (settle editor (locate workspace *scope*))
                     (list-hover-times workspace))))
      (sleep 1.5)

      (let* ((used-before (read-processor-seconds (editor-id editor)))
             (times (loop for spaces below 6
                          collect (type-and-complete workspace text spaces)))
             (used (- (read-processor-seconds (editor-id editor)) used-before)))
        (print-line "hover ~A" (describe-times hovers))
        (print-line "completion ~A" (describe-times (mapcar #'first times)))
        (print-line "messages ~A" (describe-times (mapcar #'second times)))
        (print-line "~,1F ms of processor time for a check"
                    (* 1000 (/ used (length times)))))

      (show-text workspace text *scope*))))
