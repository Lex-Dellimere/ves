;;;; The words of a file that the service gives a colour.

(defpackage :colours
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace)
  (:export #:token-line #:token-column #:token-kind #:token-traits #:token-word
           #:read-tokens #:ask-colours #:list-tokens #:find-token #:has-trait #:apply-colour-edits))

(in-package :colours)

(defstruct token
  "A word with a colour. The column counts units of UTF-16."
  line
  column
  word
  kind
  traits)

(defun list-legend (editor name)
  (read-field (editor-abilities editor) "semanticTokensProvider" "legend" name))

(defun name-traits (names flags)
  (loop for name across names
        for bit from 0
        when (logbitp bit flags)
          collect name))

(defun has-trait (trait token)
  (find trait (token-traits token) :test #'string=))

(defun cut-row (row column width)
  (cut-range row (make-range (make-position 0 column) (make-position 0 (+ column width)))))

(defun read-tokens (editor text data)
  "The words that the five numbers of each colour stand for, in the order of the text."
  (loop with rows = (coerce (split-rows text) 'vector)
        with kinds = (list-legend editor "tokenTypes")
        with traits = (list-legend editor "tokenModifiers")
        with line = 0
        with column = 0
        for index from 0 below (length data) by 5
        for (down right width kind flags) = (coerce (subseq data index (+ index 5)) 'list)
        do (incf line down)
           (setf column (if (plusp down)
                            right
                            (+ column right)))
        collect (make-token :line line
                            :column column
                            :word (cut-row (aref rows line) column width)
                            :kind (aref kinds kind)
                            :traits (name-traits traits flags))))

(defun ask-colours (workspace &optional (name *main*))
  "The whole answer, with its data and the name of the result."
  (ask-file workspace "textDocument/semanticTokens/full" :name name))

(defun list-tokens (workspace &optional (name *main*))
  (read-tokens (workspace-editor workspace)
               (shown-text workspace name)
               (read-field (ask-colours workspace name) "data")))

(defun find-token (tokens position)
  "The word that starts at a position, or NIL."
  (find-if (lambda (token)
             (and (= (token-line token) (position-line position))
                  (= (token-column token) (position-column position))))
           tokens))

(defun apply-colour-edits (data edits)
  "The numbers of the colours after a change, whose edits all name places in the old ones."
  (loop with changed = data
        for edit in (sort (coerce edits 'list) #'> :key (lambda (edit) (read-field edit "start")))
        for start = (read-field edit "start")
        for end = (+ start (read-field edit "deleteCount"))
        for new = (or (find-json edit "data") #())
        do (setf changed (concatenate 'vector (subseq changed 0 start) new (subseq changed end)))
        finally (return changed)))
