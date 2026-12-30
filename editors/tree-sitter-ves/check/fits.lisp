;;;; Which TextMate scopes and Emacs faces stand for each highlight class.

(defpackage :ves-editors/fits
  (:use :cl :ves-base)
  (:export #:fits-scope #:fits-face))

(in-package :ves-editors/fits)

(defparameter *scopes*
  '(("keyword" "keyword." "storage." "constant.language")
    ("keyword.modifier" "storage." "keyword.")
    ("keyword.return" "keyword.")
    ("keyword.directive" "storage.type.annotation")
    ("constant.builtin" "constant.language")
    ("type.builtin" "support.type" "constant.language" "storage.type")
    ("type" "entity.name." none)
    ("constructor" "entity.name.type")
    ("module" "entity.name.namespace")
    ("attribute" "entity.other.attribute-name")
    ("function" "entity.name.function" "support.function")
    ("function.call" "entity.name.function")
    ("function.builtin" "support.function")
    ("property" "variable.other" none)
    ("variable" "variable.other" "constant.numeric" none)
    ("variable.parameter" "variable.other" none)
    ("variable.builtin" "variable.language" "keyword." none)
    ("constant" "variable.other" none)
    ("number" "constant.numeric"))
  "The starts of the scopes that fit a class. none: a word without a scope fits too.")

(defparameter *faces*
  '(("keyword" "keyword")
    ("keyword.modifier" "keyword")
    ("keyword.return" "keyword")
    ("keyword.directive" "preprocessor")
    ("constant.builtin" "constant")
    ("type.builtin" "type")
    ("type" "type")
    ("constructor" "constant")
    ("module" "constant")
    ("attribute" "preprocessor")
    ("function" "function-name" "function-call")
    ("function.call" "function-call")
    ("function.builtin" "builtin")
    ("property" "property-name" "property-use")
    ("variable" "variable-name" "variable-use")
    ("variable.parameter" "variable-name" "variable-use")
    ("variable.builtin" "builtin" none)
    ("constant" "constant")
    ("number" "number")))

(defun list-fitting (class table)
  (rest (assoc class table :test #'string=)))

(defun fits-scope (class scope)
  "scope: the names around the word, or an empty text."
  (some (lambda (start)
          (if (eq start 'none)
              (string= scope "")
              (starts-with start scope)))
        (list-fitting class *scopes*)))

(defun fits-face (class face)
  "face: the name of the face, or NIL."
  (some (lambda (name)
          (if (eq name 'none)
              (null face)
              (equal face (format nil "font-lock-~A-face" name))))
        (list-fitting class *faces*)))
