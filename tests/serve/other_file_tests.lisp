;;;; What the state of one file changes in the answers about another.

(defpackage :other-file-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :text-places :editor :workspace :fixes
        :stopped-checks)
  (:export #:*other* #:*module* #:*user* #:*use*))

(in-package :other-file-tests)

(defparameter *other* "src/other.ves")

(defparameter *module*
  (list-lines "module Other {" "    one() = u32 {" "        1" "    } $ {" "        public" "    }"
              "}"))

(defparameter *user*
  (join-texts (list (list-lines "use Other" "") *halves* (list-lines "" "sum: u32 = Other::one()")))
  "A program that uses the module.")

(defparameter *use* "Other::o^ne()")

(defun find-names (workspace name)
  (read-fields (ask-file workspace "textDocument/documentSymbol" :name name) "name"))

(defun insert-line (workspace name line text)
  "Types a line, as an editor tells it."
  (let* ((place (make-position line 0))
         (range (make-range place place))
         (old (shown-text workspace name))
         (edit (make-json-object "range" range "newText" text)))
    (change-text (workspace-editor workspace)
                 (locate workspace name)
                 (apply-edits old (vector edit))
                 (make-json-object "range" range "text" text))))

(defun test-emptied-file-beside-another ()
  "A file without text shares its place with the text of the file that was opened after it."
  (with-halves (workspace)
    (open-and-rest workspace)
    (open-file workspace :name *other* :text (list-lines "first: u32 = 1"))
    (set-text (workspace-editor workspace) (locate workspace) "")
    (insert-line workspace *other* 1 (list-lines "second: u32 = 2"))
    (set-text (workspace-editor workspace) (locate workspace) (list-lines "third: u32 = 3"))
    (insert-line workspace *other* 2 (list-lines "fourth: u32 = 4"))
    (check-same "the names in the other file"
                (find-names workspace *other*)
                '("first" "second" "fourth"))))

;;; Fixes

(defun list-taken-words (workspace)
  "What the fixes for the whole program take away."
  (let ((text (shown-text workspace)))
    (loop for action in (ask-fixes workspace (make-whole-range text))
          append (loop for edit across (list-edits workspace action)
                       collect (cut-range text (read-field edit "range"))))))

(defun test-fixes-while-another-file-is-broken ()
  "A fix is offered only where its own words still stand."
  (with-halves (workspace)
    (write-file workspace *module* *other*)
    (open-and-rest workspace)
    (open-file workspace :name *other*)

    (let ((text (replace-once *halves* "half(limit)" "half(limit);")))
      (show-text workspace text)
      (set-text (workspace-editor workspace)
                (locate workspace *other*)
                (format nil "\"\"\"~%~A" *module*))
      (check-main workspace)

      (dolist (changed (list text
                             (format nil "// one~%~A" text)
                             (format nil "// one~%~A// two~%" text)))
        (show-text workspace changed)

        (dolist (words (list-taken-words workspace))
          (check-same "the words that a fix takes" (string-trim " " words) ";"))))))

(defparameter *mistakes*
  '(("starts.count +% 1" "starts.count +% \"x\"" nil)
    ("starts.count +% 1" "strats.count +% 1" nil)
    ("GPIO::toggle" "GPIO::togle" nil)
    ("Kept ->" "Keptt ->" "the nearest name is Kept"))
  "Words of the example, a mistake in them, and the title of the first fix where it is certain.")

(defun check-fixes-of-example (workspace text old new title)
  (show-text workspace (replace-text-once text old new))

  (let ((actions (ask-fixes workspace (make-whole-range (shown-text workspace)))))
    (dolist (action actions)
      (check-that "the fix has a title" (string/= (read-field action "title") ""))
      (list-edits workspace action))

    (when title
      (check-same "the first title" (read-field (first actions) "title") title))))

(defun replace-text-once (text old new)
  "Replaces the first place."
  (let ((start (or (search old text)
                   (error "~S does not stand in the text" old))))
    (join-texts (list (subseq text 0 start) new (subseq text (+ start (length old)))))))

(defun test-fixes-change-no-file-of-the-library ()
  (let ((folder (join-path *work-folder* "starts")))
    (copy-folder (project-path "examples/starts") folder :except '("build"))

    (with-workspace (workspace folder)
      (let ((text (open-file workspace)))
        (check-main workspace)
        (check-each (lambda (mistake)
                      (apply #'check-fixes-of-example workspace text mistake))
                    *mistakes*
                    :name #'second)))))

;;; Files that are not on the disk, and broken ones

(defun test-file-that-was-never-saved ()
  (with-halves (workspace)
    (open-and-rest workspace)
    (show-text workspace *user*)
    (open-file workspace :name *other* :text *module*)
    (settle (workspace-editor workspace) (locate workspace *other*))

    (loop for count from 1 to 3
          for ends = (make-string count :initial-element #\Newline)
          for notices = (show-text workspace (join-texts (list *user* ends)))
          do (check-same "messages that name the module"
                         (remove-if-not (lambda (words) (contains "Other" words))
                                        (read-fields (apply #'append (list-told notices))
                                                     "message"))
                         '()))))

(defun test-file-that-is-broken-on-the-disk-alone ()
  "The service has read the file from the disk while it waited, and the editor holds a right text."
  (with-halves (workspace)
    (open-and-rest workspace)

    (let* ((good (shown-text workspace))
           (broken (join-texts (list good (list-lines "broken: u32 = = 1")))))
      (write-file workspace broken)
      (check-that "the broken text has a message"
                  (list-shown workspace (show-text workspace broken)))

      (loop for count from 1 to 5
            for ends = (make-string count :initial-element #\Newline)
            for notices = (show-text workspace (join-texts (list good ends)))
            do (check-same "messages on the right text"
                           (read-fields (list-shown workspace notices) "message")
                           '())
               (await-rest workspace)))))

(defparameter *module-with-type*
  (replace-once *module*
                "    one()"
                (join-texts (list (list-lines "    type Pair: record {"
                                              "        first: u16"
                                              "    } $ {"
                                              "        public"
                                              "    }"
                                              "")
                                  "    one()"))))

(defun test-broken-first-item-of-a-module ()
  "The rest of the module stays known."
  (with-halves (workspace)
    (open-and-rest workspace)
    (set-text (workspace-editor workspace) (locate workspace) *user*)
    (open-file workspace :name *other* :text *module-with-type*)
    (settle (workspace-editor workspace) (locate workspace *other*))

    (check-each (lambda (mistake)
                  (destructuring-bind (old new) mistake
                    (set-text (workspace-editor workspace)
                              (locate workspace *other*)
                              (replace-once *module-with-type* old new))
                    (check-main workspace)

                    (let ((ready (ask-at workspace "prepareRename" *use*)))
                      (check-that "the function may be renamed"
                                  (and ready
                                       (not (nth-value 1 (find-json ready "message"))))))))
                '(("type Pair" "type_new Pair") ("type Pair" "typ Pair") ("record {" "record "))
                :name #'second)))
