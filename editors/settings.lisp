;;;; Builds the settings of VS Code for Ves. Its indents and folds are patterns over single lines.

(defpackage :ves-editors/settings
  (:use :cl :ves-base :ves-base/json)
  (:export #:make-settings))

(in-package :ves-editors/settings)

(defparameter *pairs* #(#("{" "}") #("[" "]") #("(" ")")))
(defparameter *text-pair* #("\"" "\""))
(defparameter *doc-pair* #("\"\"\"" "\"\"\""))

(defparameter *quoted* "\"(?:\\\\.|[^\"\\\\])*\"")

(defun make-balanced-pattern (depth)
  "Text in which each bracket is closed again, with brackets nested this deep."
  (format nil "(?:[^()\\[\\]{}\"]|~A~@[|[(\\[{]~A[)\\]}]~])*"
          *quoted*
          (when (plusp depth)
            (make-balanced-pattern (1- depth)))))

(defparameter *balanced* (make-balanced-pattern 4))

(defparameter *begun* (format nil "^\\s*[)\\]}]*~A" *balanced*))

(defparameter *closed*
  (format nil "(?!\\s*[)\\]}])~A(?:[)\\]}]~A)+" *balanced* *balanced*))

(defparameter *opened* (format nil "(?:[(\\[{]~A)+$" *balanced*))

(defparameter *goes-on* "(?=.*(?:\\band|\\bor|[-+*/%&|^<>=])\\s*$)"
  "A line that ends in an operator goes on, so nothing is closed yet.")

(defun make-enter-rule (pattern indent)
  (make-json-object "beforeText" pattern
                    "action" (make-json-object "indent" indent)))

(defun make-bracket-rule ()
  "Enter between two brackets puts the second on a line of its own."
  (make-json-object "beforeText" "[({\\[]\\s*$"
                    "afterText" "^\\s*[)}\\]]"
                    "action" (make-json-object "indent" "indentOutdent")))

(defun list-enter-rules ()
  (vector (make-bracket-rule)
          (make-enter-rule (join-texts (list "^" *closed* *opened*)) "none")
          (make-enter-rule (join-texts (list "^" *goes-on* *closed* "$")) "none")
          (make-enter-rule (join-texts (list "^" *closed* "$")) "outdent")
          (make-enter-rule (join-texts (list *begun* *opened*)) "indent")))

(defun make-closing-pair (pair)
  (make-json-object "open" (svref pair 0)
                    "close" (svref pair 1)
                    "notIn" #("string" "comment")))

(defun make-fold-markers ()
  (make-json-object "start" "^\\s*@(?:module|type|function|doc)\\s*\"\"\"\\s*$"
                    "end" "^\\s*\"\"\"\\s*$"))

(defun make-settings ()
  (make-json-object
   "brackets" *pairs*
   "autoClosingPairs" (map 'vector #'make-closing-pair
                           (concatenate 'vector *pairs* (list *doc-pair* *text-pair*)))
   "surroundingPairs" (concatenate 'vector *pairs* (list *text-pair*))
   "wordPattern" "[A-Za-z_]\\w*|0x[0-9A-Fa-f_]+|[0-9][0-9_]*(?:\\.[0-9][0-9_]*)?[A-Za-z]*"
   "folding" (make-json-object "markers" (make-fold-markers))
   "indentationRules" (make-json-object "increaseIndentPattern" "^.*[({\\[]\\s*$"
                                        "decreaseIndentPattern" "^\\s*[)}\\]]")
   "onEnterRules" (list-enter-rules)))
