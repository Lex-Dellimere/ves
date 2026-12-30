;;;; Ten thousand random edits of two files, after which the service has to know them as before.

(defpackage :random-edit-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :colours :selections))

(in-package :random-edit-tests)

(defparameter *names* '("src/main.ves" "src/tools/sensor.ves"))
(defparameter *count* 10000)
(defparameter *seed* 4)
(defparameter *edits-between-colours* 20)
(defparameter *edits-between-checks* 250)
(defparameter *most-growth* 4096 "KiB.")

(defparameter *pieces*
  `("{" "}" "(" ")" "[" "]" "\"" ,(string #\Newline) " " "=" "->" "::" "." ".." "," "when " "for "
    "x" "Low" "_" "$" "?" "+" "-" "0" "1e" "漢" "😀" "@function" "\"\"\"" ,(string #\Tab)
    ,(coerce '(#\Return #\Newline) 'string) "var " "ret " "type " "record " "<" ">" "|" "%" "^"
    ":"))

;;; Edits

(defstruct edit
  "The words from start to end give way to the text."
  start
  end
  text)

(defun draw-new-piece (chance start)
  (make-edit :start start :end start :text (choose chance *pieces*)))

(defun draw-cut (chance text start)
  (make-edit :start start
             :end (min (length text) (+ start (choose chance '(1 1 1 2 5 20 100))))
             :text ""))

(defun draw-copy (chance text start)
  "Words from another place of the text."
  (let* ((source (draw-below chance (1+ (length text))))
         (end (min (length text) (+ start (draw-below chance 30))))
         (source-end (min (length text) (+ source (draw-below chance 40)))))
    (make-edit :start start :end end :text (subseq text source source-end))))

(defun draw-edit (chance text)
  "An edit, or NIL when the file gets its first text again."
  (let ((kind (draw-fraction chance))
        (start (draw-below chance (1+ (length text)))))
    (cond ((< kind 0.45d0) (draw-new-piece chance start))
          ((< kind 0.8d0) (draw-cut chance text start))
          ((< kind 0.9d0) (draw-copy chance text start))
          (t nil))))

(defun type-edit (workspace name edit)
  (let ((text (shown-text workspace name)))
    (change-text (workspace-editor workspace)
                 (locate workspace name)
                 (join-texts (list (subseq text 0 (edit-start edit))
                                   (edit-text edit)
                                   (subseq text (edit-end edit))))
                 (make-json-object "range" (make-range (find-position text (edit-start edit))
                                                       (find-position text (edit-end edit)))
                                   "text" (edit-text edit)))))

(defun describe-edit (number name edit)
  (format nil "edit ~D with seed ~D, in ~A from ~D to ~D, ~S"
          number *seed* name (edit-start edit) (edit-end edit) (edit-text edit)))

;;; Questions between the edits

(defun draw-position (chance text)
  (find-position text (draw-below chance (1+ (length text)))))

(defun check-ends-of-colours (editor text data)
  "No colour goes past the end of its line, where the word would be cut short."
  (loop for token in (read-tokens editor text data)
        for index from 2 by 5
        do (check-same (format nil "the width of a colour in line ~D" (token-line token))
                       (position-column (find-position (token-word token)
                                                       (length (token-word token))))
                       (aref data index))))

(defun change-colours (workspace name old)
  "The numbers of the colours by the changes since an answer."
  (let ((answer (ask-file workspace "textDocument/semanticTokens/full/delta"
                          :name name
                          :more (list "previousResultId" (read-field old "resultId")))))
    (multiple-value-bind (data is-whole) (find-json answer "data")
      (if is-whole
          data
          (apply-colour-edits (read-field old "data") (find-json answer "edits"))))))

(defun check-colours (workspace name known)
  "The change of the colours leads to what the whole answer gives. Known holds the last answers."
  (let* ((old (gethash name known))
         (changed (and old (change-colours workspace name old)))
         (new (ask-colours workspace name)))
    (when old
      (check-ends-of-colours (workspace-editor workspace) (shown-text workspace name) changed)
      (check-same "the colours by changes" changed (read-field new "data")))

    (setf (gethash name known) new)))

(defun ask-at-random-place (workspace name chance)
  "The answers may be anything, since the text may be anything."
  (let* ((position (draw-position chance (shown-text workspace name)))
         (line (position-line position)))
    (ask-file workspace "textDocument/completion" :name name :more (list "position" position))
    (ask-file workspace "textDocument/typeDefinition" :name name :more (list "position" position))
    (ask-file workspace "textDocument/rangeFormatting"
              :name name
              :more (list "range" (make-line-range line (+ line 5))
                          "options" (make-json-object "tabSize" 4 "insertSpaces" t)))
    (setf (editor-notices (workspace-editor workspace))
          (settle (workspace-editor workspace) (locate workspace name)))))

(defun check-no-early-end (editor)
  "The service tells it in its log when a check ended before its time."
  (take-waiting editor)
  (check-same "words in the log"
              (list-notes (editor-notices editor) "window/logMessage")
              '())
  (setf (editor-notices editor) '()))

(defun do-edit (workspace number chance firsts known)
  (let* ((name (choose chance *names*))
         (edit (draw-edit chance (shown-text workspace name))))
    (if edit
        (handler-bind ((error (lambda (problem)
                                (error "~A: ~A" (describe-edit number name edit) problem))))
          (type-edit workspace name edit)

          (when (zerop (mod number *edits-between-colours*))
            (check-colours workspace name known)
            (check-growth workspace name (draw-position chance (shown-text workspace name))))

          (when (zerop (mod number *edits-between-checks*))
            (ask-at-random-place workspace name chance))

          (check-no-early-end (workspace-editor workspace)))
        (set-text (workspace-editor workspace)
                  (locate workspace name)
                  (cdr (assoc name firsts :test #'string=))))))

;;; The test

(defun read-memory (editor)
  "KiB that the service holds, in memory and in swap."
  (loop for line in (split-lines (read-text (format nil "/proc/~D/status" (editor-id editor))))
        when (or (starts-with "VmRSS:" line) (starts-with "VmSwap:" line))
          sum (parse-integer (second (split-words line)))))

(defun do-edits (workspace firsts)
  "Gives by how many KiB the memory grew after the first tenth of the edits."
  (loop with editor = (workspace-editor workspace)
        with chance = (make-chance *seed*)
        with known = (make-hash-table :test 'equal)
        with before = 0
        for number below *count*
        do (when (= number (floor *count* 10))
             (setf before (read-memory editor)))
           (do-edit workspace number chance firsts known)
        finally (return (- (read-memory editor) before))))

(defparameter *abilities*
  (parse-json "{\"textDocument\": {\"publishDiagnostics\": {\"relatedInformation\": true}},
\"workspace\": {\"semanticTokens\": {\"refreshSupport\": true}}}"))

(defun test-ten-thousand-random-edits ()
  (with-workspace (workspace (copy-project "sensor") :session (:abilities *abilities*))
    (let ((firsts (loop for name in *names*
                        collect (cons name (open-file workspace :name name)))))
      (check-main workspace)

      (let ((growth (do-edits workspace firsts)))
        (check-that (format nil "the memory grows by less than 4 MiB, here ~D KiB" growth)
                    (<= growth *most-growth*)))

      (loop for (name . text) in firsts
            do (set-text (workspace-editor workspace) (locate workspace name) text))

      (setf (editor-notices (workspace-editor workspace)) (check-main workspace))
      (check-no-early-end (workspace-editor workspace))
      (check-parts (hover-text workspace "Sensor::^sort") "Sorts one reading."))))
