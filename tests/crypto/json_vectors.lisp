;;;; Reads the published vector files that are JSON.

(require :octets (merge-pathnames "models/octets.lisp" *load-truename*))
(require :base (merge-pathnames "base.lisp" *load-truename*))

(defpackage :json-vectors
  (:use :cl :octets)
  (:import-from :ves-base #:folder-of #:join-path #:read-text)
  (:import-from :ves-base/json #:parse-json #:find-json)
  (:export #:read-document #:find-member #:find-hex #:list-wycheproof))

(in-package :json-vectors)

(defparameter *folder*
  (join-path (folder-of (sb-ext:native-namestring *load-truename*)) "vectors"))

(defun read-document (name)
  "The value in a file. An object is a hash table and a list a vector."
  (parse-json (read-text (join-path *folder* name))))

(defun find-member (object &rest names)
  "Goes from an object to a value inside it, one name for each level, or gives nil."
  (values (apply #'find-json object names)))

(defun find-hex (object &rest names)
  "The bytes that a text of hex digits stands for."
  (parse-hex (apply #'find-member object names)))

(defun list-wycheproof (name)
  "Every test of a Wycheproof file in a list with the group it belongs to."
  (loop for group across (find-member (read-document (join-path "wycheproof" name)) "testGroups")
        append (loop for test across (find-member group "tests")
                     collect (list group test))))

(provide :json-vectors)
