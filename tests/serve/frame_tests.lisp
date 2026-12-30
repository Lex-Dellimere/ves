;;;; Names that stand for a frame or a unit: what the service says of them and how it renames them.

(defpackage :frame-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :colours :fixes)
  (:export #:*turning* #:with-frames))

(in-package :frame-tests)

(defparameter *turning* "src/tools/turning.ves")

(defmacro with-frames ((workspace) &body body)
  "Binds the project frames with both of its files open."
  `(with-workspace (,workspace (copy-project "frames"))
     (open-file ,workspace)
     (open-file ,workspace :name *turning*)
     (check-main ,workspace)
     ,@body))

(defun find-line (workspace name words)
  "The line with the words, which stand once in the file."
  (let ((text (shown-text workspace name)))
    (check-same (format nil "places of ~S" words) (count-places words text) 1)
    (count-lines text (search words text))))

(defun list-lines-of-uses (workspace name mark)
  "The lines of all uses, which have to stand in the same file."
  (let ((uses (ask-at workspace "references" mark
                      :name name
                      :more (list "context" (make-json-object "includeDeclaration" t)))))
    (check-same-set "files" (read-fields uses "uri") (list (make-uri (locate workspace name))))
    (read-fields uses "range" "start" "line")))

(defun rename-at (workspace name mark new-name)
  (ask-at workspace "rename" mark :name name :more (list "newName" new-name)))

;;; Descriptions and definitions

(defparameter *descriptions*
  `((,*turning* "later(by: Transform<^From" "From: frame"
     "Stands for a frame. Each call of later says which.")
    (,*turning* "later(by: Transform<From, To>, vector: vector3 of ^Amount" "Amount: unit"
     "Stands for a unit. Each call of later says which.")
    (,*turning* "gone: vector3 of Amount in ^From" "From: frame"
     "Stands for a frame. Each call of later says which.")
    (,*turning* "first: vector3 of ^Size in From" "Size: unit"
     "Stands for a unit. Each use of the type Reading says which.")
    (,*turning* ,(format nil "back: Transform<^To, From>~%") "To: frame"
     "Stands for a frame. Each use of the type Way says which.")
    (,*turning* "fixed32 of ^Way1 per seconds" "Way1: unit"
     "Stands for a unit. Each call of rate says which.")
    (,*main* "flat(vector: vector3 in ^body" "frame body" "")
    (,*main* "sensor, body, ^metres per" "unit metres" ""))
  "A file, a place, the code and the sentence that describe it.")

(defun test-frame-or-unit-is-described ()
  (with-frames (workspace)
    (check-each (lambda (row)
                  (destructuring-bind (name mark code sentence) row
                    (check-parts (hover-text workspace mark name)
                                 (format nil "```ves~%~A~%```" code)
                                 sentence)))
                *descriptions*
                :name #'second)))

(defun test-frame-leads-to-its-first-place ()
  (with-frames (workspace)
    (loop for (name mark words) in `((,*turning* "gone: vector3 of Amount in ^From" "    later(by")
                                     (,*turning* "first: vector3 of Size in ^From"
                                      "    type Reading")
                                     (,*turning* "own_body: vector3 of seconds in ^body"
                                      "    frame body")
                                     (,*main* "plain: vector3 in ^body" "frame body"))
          do (check-same (format nil "the line of ~A" mark)
                         (read-field (ask-at workspace "definition" mark :name name)
                                     "range" "start" "line")
                         (find-line workspace name words)))))

(defun test-frame-belongs-to-one-function ()
  (with-frames (workspace)
    (flet ((check-lines (mark &rest lines)
             (check-same mark (list-lines-of-uses workspace *turning* mark) lines)))
      (let ((first (find-line workspace *turning* "    later(by")))
        (check-lines "later(by: Transform<^From" first (+ first 1) (+ first 2)))

      (let ((first (find-line workspace *turning* "    type Way<")))
        (check-lines "type Way<^From" first (+ first 1) (+ first 2)))

      (check-lines "frame ^body"
                   (find-line workspace *turning* "frame body")
                   (find-line workspace *turning* "seconds in body")))))

;;; New names

(defun replace-in-rows (text first count old new)
  "The text with a word replaced in some of its lines."
  (join-rows (loop for row in (split-rows text)
                   for line from 0
                   collect (if (< (1- first) line (+ first count))
                               (replace-text row old new)
                               row))))

(defun test-rename-of-a-frame-stays-in-its-function ()
  (with-frames (workspace)
    (let ((changes (read-field (rename-at workspace *turning* "gone: vector3 of Amount in ^From"
                                          "Old")
                               "changes"))
          (text (shown-text workspace *turning*)))
      (check-same "the count of files" (hash-table-count changes) 1)
      (check-same "the text after the rename"
                  (apply-edits text
                               (read-field changes (make-uri (locate workspace *turning*))))
                  (replace-in-rows text (find-line workspace *turning* "    later(by") 3
                                   "From" "Old")))))

(defparameter *taken-names*
  `((,*turning* "later(by: Transform<^From" "To" "Amount" "Transform" "from")
    (,*turning* "other: vector3 in ^From" "T" "Low" "Middle")
    (,*turning* "type ^Middle" "From" "T")
    (,*turning* ,(format nil "        ^High~%") "From" "T")
    (,*turning* "type Way<^From" "To")
    (,*main* "frame ^body" "world" "Body" "u8")
    (,*main* "unit ^metres" "bool"))
  "A file, a place, and names that it may not get.")

(defun test-taken-name-is-refused ()
  (with-frames (workspace)
    (loop for (name mark . new-names) in *taken-names*
          do (dolist (new-name new-names)
               (check-that (format nil "~A may not become ~A" mark new-name)
                           (not (nth-value 1 (find-json (rename-at workspace name mark new-name)
                                                        "changes"))))))))

(defun test-name-of-another-function-is-free ()
  (with-frames (workspace)
    (let ((changes (read-field (rename-at workspace *turning* "later(by: Transform<^From" "Way2")
                               "changes")))
      (check-parts (apply-edits (shown-text workspace *turning*)
                                (read-field changes (make-uri (locate workspace *turning*))))
                   "later(by: Transform<Way2, To>"))

    (read-field (rename-at workspace *turning* "type ^Middle" "Second") "changes")))

;;; Frames of the program itself

(defparameter *framed* (read-source "framed.ves"))

(defparameter *places-of-names*
  '(("body" (2 6) (6 24) (6 43) (8 31) (14 25))
    ("world" (4 6) (8 55))
    ("m" (0 5) (8 26) (8 50) (9 32)))
  "Each name with the line and the column of all its places, the declaration first.")

(defun check-name-at (workspace word place places)
  "Every place knows all others, leads to the declaration and shows it."
  (let* ((position (apply #'make-position place))
         (more (list "position" position "context" (make-json-object "includeDeclaration" t)))
         (row (nth (first (first places)) (split-rows *framed*))))
    (check-same (format nil "the uses of ~A at ~A" word place)
                (sort (loop for start in (read-fields (ask-file workspace "textDocument/references"
                                                                :more more)
                                                      "range" "start")
                            collect (list (position-line start) (position-column start)))
                      (lambda (one other)
                        (or (< (first one) (first other))
                            (and (= (first one) (first other))
                                 (< (second one) (second other))))))
                places)
    (check-same "the line of the definition"
                (read-field (ask-file workspace "textDocument/definition" :more more)
                            "range" "start" "line")
                (first (first places)))
    (check-parts (read-field (ask-file workspace "textDocument/hover" :more more)
                             "contents" "value")
                 (format nil "```ves~%~A~%```" row))))

(defun test-frame-in-all-its-places ()
  "A frame stands behind the word in, with a unit before it or without one."
  (with-workspace (workspace (make-files "build.ves" (read-source "build.ves") *main* *framed*))
    (open-file workspace)
    (check-main workspace)

    (loop for (word . places) in *places-of-names*
          do (dolist (place places)
               (check-name-at workspace word place places)))))

;;; Colours, and mistakes

(defun list-tokens-of (workspace name words &key (lines 1))
  "The coloured words in some lines, from the one with the words on."
  (let ((first (find-line workspace name words)))
    (remove-if-not (lambda (token)
                     (<= first (token-line token) (+ first lines -1)))
                   (list-tokens workspace name))))

(defun test-frames-have-the-colour-of-a-type-parameter ()
  (with-frames (workspace)
    (let ((names (remove-if-not (lambda (token)
                                  (member (token-word token) '("From" "To" "Amount")
                                          :test #'string=))
                                (list-tokens-of workspace *turning* "    later(by" :lines 3))))
      (check-same "the count of names" (length names) 10)
      (check-same-set "colours" (mapcar #'token-kind names) '("typeParameter"))
      (check-same "names that are declared here"
                  (loop for token in names
                        when (has-trait "declaration" token)
                          collect (token-word token))
                  '("From" "To" "Amount")))

    (check-same "the colours of the frame body"
                (loop for token in (list-tokens-of workspace *main* "flat(vector")
                      when (string= (token-word token) "body")
                        collect (token-kind token))
                '("type" "type"))))

(defun write-turned (frame unit other)
  (let ((source (read-source "turned.ves")))
    (loop for word in (list frame unit other)
          do (let ((place (search "%s" source)))
               (setf source (join-texts (list (subseq source 0 place)
                                              word
                                              (subseq source (+ place 2)))))))

    source))

(defun test-misspelt-frame-is-mended ()
  (let ((wanted (write-turned "body" "metres" "world")))
    (with-workspace (workspace (make-files "build.ves" (read-source "build.ves") *main* wanted))
      (open-file workspace)
      (check-each (lambda (words)
                    (check-only-fix workspace
                                    (show-text workspace (apply #'write-turned words))
                                    wanted))
                  '(("boddy" "metres" "world") ("body" "metrs" "world") ("body" "metres" "wrld"))
                  :name #'princ-to-string))))
