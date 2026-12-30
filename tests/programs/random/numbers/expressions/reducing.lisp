;;;; Cuts a program of expressions that fails down to a small one that fails in the same way.

(defpackage :expressions-reducing
  (:use :cl :ves-base :expressions-types :expressions-nodes)
  (:import-from :expressions #:make-seed-draft)
  (:import-from :expressions-judging #:judge-draft #:find-address-bits)
  (:import-from :argument-runs #:prepare-folder)
  (:import-from :expressions-text #:node-text #:print-draft)
  (:export #:cut-down))

(in-package :expressions-reducing)

(defstruct trial
  "A program as it is cut, how it failed at first and what its last text read."
  draft
  folder
  compiler
  platform
  first-kind
  first-detail
  ;; The names that the last text read on lines of their own.
  unread)

(defun judge-trial (trial)
  (multiple-value-bind (kind detail unread)
      (judge-draft (trial-draft trial)
                   (trial-folder trial)
                   (trial-compiler trial)
                   (trial-platform trial))
    (when unread
      (setf (trial-unread trial) unread))

    (values kind detail)))

(defun write-trial-text (trial)
  (multiple-value-bind (text unread) (print-draft (trial-draft trial))
    (setf (trial-unread trial) unread)

    text))

(defun find-lost-name (detail)
  "The name that the compiler finds declared nowhere, or NIL."
  (when (starts-with "V0201 " detail)
    (let ((words (split-words detail)))
      (when (equal (cddr words) '("is" "declared" "nowhere"))
        (second words)))))

(defun is-still-failing (trial)
  (multiple-value-bind (kind detail) (judge-trial trial)
    (and (eq kind (trial-first-kind trial))
         (string= (cut-text detail 5) (cut-text (trial-first-detail trial) 5))
         (let ((lost (find-lost-name detail)))
           (or (not lost)
               (contains (format nil "~a: " lost) (write-trial-text trial)))))))

(defun is-top-node (node draft)
  (let ((second-reactor (draft-second-reactor draft)))
    (or (member node (draft-body draft))
        (find node (draft-items draft))
        (and second-reactor (member node (second-reactor-lines second-reactor))))))

(defun list-droppable (node draft)
  "The lines among the parts of the node, and the node itself when it stands at the top."
  (append (remove-if-not (lambda (part)
                           (and (node-p part) (eq (node-role part) :line)))
                         (node-parts node))
          (when (is-top-node node draft)
            (list node))))

(defun drop-lines (trial)
  "Drops each line and top part without which the program fails as before. True if one went."
  (let ((changed nil))
    (dolist (node (list-every-node (trial-draft trial)) changed)
      (dolist (part (list-droppable node (trial-draft trial)))
        (unless (node-is-dropped part)
          (setf (node-is-dropped part) t)

          (if (is-still-failing trial)
              (setf changed t)
              (setf (node-is-dropped part) nil)))))))

(defun list-inner-values (node is-fitting)
  "The nodes one and two steps inside the node that may stand in its place."
  (loop for child in (list-children node)
        when (funcall is-fitting child)
          collect child
        append (remove-if-not is-fitting (list-children child))))

(defun make-constant (value text kind &key (low 0) (high 0))
  (make-node (list text) 'expressions-model:work-constant (list value)
             :kind kind :low low :high high))

(defun list-constants (node)
  (let ((kind (node-kind node)))
    (case (kind-form kind)
      (:number (loop for value in (list 0 1 (node-low node) (node-high node))
                     when (and (<= (node-low node) value (node-high node))
                               (<= (kind-low kind) value (kind-high kind)))
                       collect (make-constant value
                                              (format nil "(~d as ~a)" value (kind-name kind))
                                              kind
                                              :low value
                                              :high value)))
      (:bool (list (make-constant nil "false" kind)
                   (make-constant t "true" kind))))))

(defun list-simple-values (node)
  "Shorter nodes that may stand in the place of this one."
  (let ((kind (node-kind node)))
    (flet ((is-fitting (other)
             (and kind
                  (eq (node-kind other) kind)
                  (<= (node-low node) (node-low other))
                  (<= (node-high other) (node-high node)))))
      (append (list-inner-values node #'is-fitting)
              (when (and kind (not (node-is-literal node)))
                (list-constants node))))))

(defun shorten-node (trial node)
  "Puts a shorter node in the place of this one. True when the program still fails."
  (let ((before (length (node-text node (trial-unread trial)))))
    (dolist (other (list-simple-values node) nil)
      (when (< (length (node-text other (trial-unread trial))) before)
        (setf (node-other node) other)

        (when (is-still-failing trial)
          (return t))

        (setf (node-other node) nil)))))

(defun shorten-values (trial)
  (let ((draft (trial-draft trial))
        (changed nil))
    (dolist (node (list-every-node draft) changed)
      (unless (or (node-is-dropped node)
                  (node-other node)
                  (eq (node-role node) :line)
                  (find node (draft-items draft)))
        (when (shorten-node trial node)
          (setf changed t))))))

(defun print-kind (kind detail)
  (format t "~a ~a~%"
          (case kind
            (:right "same")
            (:wrong "different")
            (t (string-downcase kind)))
          detail))

(defun cut-trial (trial)
  "Cuts until nothing more goes, and prints what is left."
  (loop for is-lines-changed = (drop-lines trial)
        for is-values-changed = (shorten-values trial)
        while (or is-lines-changed is-values-changed))

  (format t "~a~%" (write-trial-text trial))

  (multiple-value-bind (kind detail) (judge-trial trial)
    (print-kind kind detail)))

(defun keep-small (folder keep seed)
  (let ((kept (join-path keep (format nil "small_~d" seed))))
    (when (is-folder kept)
      (delete-folder kept))

    (make-folder kept)
    (copy-folder folder kept)))

(defun cut-down (seed &key compiler platform keep)
  "Gives the exit code: 1 when the program of the seed does not fail."
  (let ((*address-bits* (find-address-bits platform)))
    (with-work-folder (folder)
      (prepare-folder folder platform)

      (let ((trial (make-trial :draft (make-seed-draft seed)
                               :folder folder
                               :compiler compiler
                               :platform platform)))
        (multiple-value-bind (kind detail) (judge-trial trial)
          (print-kind kind detail)

          (if (member kind '(:right :skipped))
              1
              (progn
                (setf (trial-first-kind trial) kind)
                (setf (trial-first-detail trial) detail)
                (cut-trial trial)

                (when keep
                  (keep-small folder keep seed))

                0)))))))
