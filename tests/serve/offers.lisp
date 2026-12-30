;;;; What completion offers at a place.

(defpackage :offers
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace)
  (:export #:ask-offers #:ask-offers-on-line #:insert-row #:list-labels))

(in-package :offers)

(defun list-labels (offers)
  (read-fields offers "label"))

(defun ask-offers-at (workspace position name)
  (coerce (read-field (ask-file workspace "textDocument/completion"
                                :name name
                                :more (list "position" position))
                      "items")
          'list))

(defun ask-offers (workspace marked &optional (name *main*))
  "Puts the text without its ^ into the editor, and asks at the place of the ^."
  (multiple-value-bind (text offset) (remove-mark marked)
    (show-text workspace text name)
    (ask-offers-at workspace (find-position text offset) name)))

(defun insert-row (text line row)
  (let ((rows (split-rows text)))
    (join-rows (append (subseq rows 0 line) (list row) (nthcdr line rows)))))

(defun ask-offers-on-line (workspace line words &optional (name *main*))
  "Asks behind words that stand alone on a line of their own, which goes away again."
  (let ((text (shown-text workspace name)))
    (show-text workspace (insert-row text line words) name)

    (prog1 (ask-offers-at workspace (make-position line (length words)) name)
      (show-text workspace text name))))
