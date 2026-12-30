;;;; What the window of the Ves editor agrees on with the service, beyond the common protocol.

(defpackage :window-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :colours))

(in-package :window-tests)

(defparameter *tips* "src/tools/tips.ves")

(defparameter *abilities*
  (parse-json "{\"general\": {\"positionEncodings\": [\"utf-8\", \"utf-16\"]},
\"workspace\": {\"semanticTokens\": {\"refreshSupport\": true}},
\"textDocument\": {\"publishDiagnostics\": {}},
\"experimental\": {\"ves\": {\"versions\": true}}}"))

(defmacro with-window ((workspace) &body body)
  "Binds the project tips in an editor that counts columns in bytes. No file is open yet."
  `(with-workspace (,workspace (copy-project "tips")
                    :session (:abilities *abilities* :tips :unsaid))
     ,@body))

(defun test-agreement-of-the-window ()
  (with-window (workspace)
    (let* ((abilities (editor-abilities (workspace-editor workspace)))
           (own (read-field abilities "experimental" "ves")))
      (check-same "the unit of columns" (read-field abilities "positionEncoding") "utf-8")
      (check-same "the protocol" (read-field own "protocol") 1)
      (read-field own "requests" "ves/tips")
      (read-field own "requests" "ves/values")
      (check-same "the kinds of a graph"
                  (read-fields (read-field own "requests" "ves/graph" "of") "word")
                  '("modules" "reactors")))))

;;; Colours

(defun ask-first-colours (workspace)
  "The whole message with the colours that come before the first check has ended."
  (let ((editor (workspace-editor workspace)))
    (take-answer editor
                 (ask-later editor
                            "textDocument/semanticTokens/full"
                            (make-file-item (locate workspace *tips*))))))

(defun check-notices-of-check (notices)
  "Word that a text was checked, and a wish to ask for its colours again."
  (let ((told (list-notes notices "ves/checked"))
        (wishes (remove-if-not (lambda (notice)
                                 (ends-with "/refresh" (read-field notice "method")))
                               notices)))
    (check-that "there is word of a check" told)
    (check-same "the version that was checked"
                (read-field (first (last told)) "documents" 0 "version")
                1)
    (check-same "wishes to colour again" (length wishes) 1)))

(defun test-colours-before-the-first-check ()
  (with-window (workspace)
    (open-file workspace :name *tips*)

    (let* ((early (ask-first-colours workspace))
           (first-data (read-field early "result" "data")))
      (check-that "there are colours at once" (> (length first-data) 100))
      (check-same "the versions"
                  (read-field early "ves")
                  (make-json-object "version" 1 "checked" 0))
      (check-notices-of-check (settle (workspace-editor workspace) (locate workspace *tips*)))

      (let ((late (read-field (ask-colours workspace *tips*) "data")))
        (check-that "there are colours after the check" (> (length late) 100))
        (check-that "the check adds to them" (not (is-same late first-data)))))))

(defun ask-changed-colours (workspace result)
  (ask-file workspace "textDocument/semanticTokens/full/delta"
            :name *tips*
            :more (list "previousResultId" result)))

(defun test-changed-colours ()
  (with-window (workspace)
    (let ((text (open-file workspace :name *tips*)))
      (settle (workspace-editor workspace) (locate workspace *tips*))

      (let ((old (ask-colours workspace *tips*)))
        (set-text (workspace-editor workspace)
                  (locate workspace *tips*)
                  (replace-once text "reading * 3" "reading * 34 + 5"))

        (let ((edits (read-field (ask-changed-colours workspace (read-field old "resultId"))
                                 "edits")))
          (check-same "the colours after the change"
                      (apply-colour-edits (read-field old "data") edits)
                      (read-field (ask-colours workspace *tips*) "data"))
          (check-that "the change is small"
                      (< (reduce #'+ (read-fields edits "data") :key #'length) 100))))

      (check-that "a result that nobody knows gives all colours"
                  (read-field (ask-changed-colours workspace "999") "data")))))

(defun test-colours-of-some-lines ()
  (with-window (workspace)
    (open-file workspace :name *tips*)

    (let ((data (read-field (ask-file workspace "textDocument/semanticTokens/range"
                                      :name *tips*
                                      :more (list "range" (make-line-range 9 13)))
                            "data")))
      (check-that "it is a part of them" (< 20 (length data) 100))
      (check-same "the first line" (aref data 0) 10))))

(defun test-columns-in-bytes ()
  "The two letters before the sign = take three and four bytes."
  (with-window (workspace)
    (let ((text (open-file workspace :name *tips*)))
      (show-text workspace
                 (format nil "~C~C = 5~%~A" (code-char #x6F22) (code-char #x1F600) text)
                 *tips*)

      (let ((data (read-field (ask-colours workspace *tips*) "data")))
        (check-same "the line and the column of the first colour"
                    (coerce (subseq data 0 2) 'list)
                    '(0 10))))))

;;; Values and tips beside the lines

(defun list-values (workspace first end)
  "The text, the kind and the handle of each value in the lines."
  (map 'list
       (lambda (value)
         (list (read-field value "text") (read-field value "known") (read-field value "handle")))
       (ask-file workspace "ves/values"
                 :name *tips*
                 :more (list "range" (make-line-range first end)))))

(defun test-values-beside-the-lines ()
  (with-window (workspace)
    (open-file workspace :name *tips*)
    (settle (workspace-editor workspace) (locate workspace *tips*))

    (let ((values (list-values workspace 0 8)))
      (check-that "a value is there"
                  (member '("0" "value" "Tools::Tips::no_var::total") values :test #'equal))
      (check-that "a range is there"
                  (member '("0..131070" "range" "Tools::Tips::no_var::twice") values
                          :test #'equal)))))

(defparameter *severity-of-hints* 4)

(defun list-hints (message)
  (remove *severity-of-hints* (or (find-json message "params" "diagnostics") #())
          :key (lambda (told) (read-field told "severity"))
          :test #'/=))

(defun await-hints (workspace count)
  "The first message that has as many hints."
  (loop with end = (+ (get-internal-real-time) (* 60 internal-time-units-per-second))
        while (< (get-internal-real-time) end)
        do (let* ((message (or (read-message (workspace-editor workspace) :seconds 40)
                               (error "no more messages")))
                  (hints (list-hints message)))
             (when (>= (length hints) count)
               (return hints)))
        finally (error "there never were ~D hints" count)))

(defun test-tips-as-hints ()
  (with-window (workspace)
    (open-file workspace :name *tips*)

    (let* ((hints (await-hints workspace 7))
           (actions (ask-fixes workspace (read-field (aref hints 0) "range") *tips*)))
      (check-same "the count of hints" (length hints) 7)
      (check-same "the action of the first" (read-fields actions "title") '("take away var"))
      (check-that "it has an edit"
                  (plusp (hash-table-count (read-field (first actions) "edit" "changes")))))))
