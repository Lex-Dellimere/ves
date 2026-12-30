;;;; Lists the places in a Ves module where one small change makes a fault.

(require :tokens (merge-pathnames "tokens.lisp" *load-truename*))
(require :modules (merge-pathnames "modules.lisp" *load-truename*))
(require :finder (merge-pathnames "finder.lisp" *load-truename*))
(require :token-changes (merge-pathnames "token_changes.lisp" *load-truename*))
(require :block-changes (merge-pathnames "block_changes.lisp" *load-truename*))

(defpackage :walk
  (:use :cl :tokens :modules :finder)
  (:import-from :token-changes #:change-token)
  (:import-from :block-changes #:change-function)
  (:export #:list-changes))

(in-package :walk)

(defun change-item (finder item claimed)
  (let ((first (item-first item))
        (last (item-last item)))
    (setf (finder-owner finder) (item-name item))

    (when (is-function (finder-module finder) first)
      (change-function finder first last))

    (loop for place from first to last
          unless (gethash place claimed)
            do (change-token finder place))))

(defun list-changes (text signatures)
  "Every change of a module, in the order of its lines. signatures is a table from Module::name to
the types of the parameters."
  (let* ((finder (open-finder text signatures))
         (module (finder-module finder))
         (claimed (list-claimed-places module)))
    (dolist (item (list-items module))
      (unless (string= (read-word module (item-first item)) "use")
        (change-item finder item claimed)))

    (list-found finder)))

(provide :walk)
