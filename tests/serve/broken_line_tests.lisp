;;;; Programs without one of their closing brackets, and the words that keep their colour.

(defpackage :broken-line-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :colours))

(in-package :broken-line-tests)

(defparameter *examples* '("motor" "starts" "crypto/signed_boot"))
(defparameter *uncounted-kinds* '("number" "string" "comment"))
(defparameter *least* 96/100)

(defun is-closing-bracket (text offset)
  "Whether a bracket stands there that is no end of an arrow."
  (and (find (char text offset) ")>]")
       (not (and (plusp offset)
                 (char= (char text (1- offset)) #\-)))))

(defun list-brackets (text)
  (loop for offset below (length text)
        when (is-closing-bracket text offset)
          collect offset))

(defun hash-kinds (tokens)
  "The kind of the word at each line and column."
  (let ((kinds (make-hash-table :test 'equal)))
    (dolist (token tokens kinds)
      (setf (gethash (list (token-line token) (token-column token)) kinds)
            (token-kind token)))))

(defun move-place (token position)
  "Where the word stands once the letter at the position is gone."
  (let ((column (token-column token)))
    (list (token-line token)
          (if (and (= (token-line token) (position-line position))
                   (> column (position-column position)))
              (1- column)
              column))))

(defun count-kept (tokens kinds position)
  (loop for token in tokens
        count (equal (gethash (move-place token position) kinds) (token-kind token))))

(defun count-kept-colours (editor path seed)
  "Takes eight brackets away, one at a time. Gives how many words kept their colour, and of how
many."
  (let* ((text (open-text editor path))
         (tokens (progn
                   (settle editor path)
                   (remove-if (lambda (token)
                                (member (token-kind token) *uncounted-kinds* :test #'string=))
                              (ask-tokens editor path))))
         (brackets (list-brackets text))
         (offsets (choose-some (make-chance seed) brackets (min 8 (length brackets)))))
    (values (loop for offset in (coerce offsets 'list)
                  for broken = (join-texts (list (subseq text 0 offset)
                                                 (subseq text (1+ offset))))
                  do (set-text editor path broken)
                     (settle editor path)
                  sum (count-kept tokens
                                  (hash-kinds (ask-tokens editor path))
                                  (find-position text offset)))
            (* (length tokens) (length offsets)))))

(defun ask-tokens (editor path)
  (read-tokens editor
               (read-text-of editor path)
               (read-field (request editor
                                    "textDocument/semanticTokens/full"
                                    (make-file-item path))
                           "data")))

(defun test-colours-without-a-closing-bracket ()
  (let ((kept 0)
        (all 0))
    (loop for example in *examples*
          for seed from 0
          do (with-editor (editor :ends-well nil)
               (start-session editor nil :tips :unsaid)

               (multiple-value-bind (kept-here all-here)
                   (count-kept-colours editor
                                       (real-path (project-path "examples" example "src/main.ves"))
                                       seed)
                 (incf kept kept-here)
                 (incf all all-here))))

    (check-that (format nil "~D of ~D words keep their colour" kept all)
                (>= kept (* *least* all)))))
