;;;; The tree of a random program: its nodes, the names in sight, the functions and the draft.

(defpackage :expressions-nodes
  (:use :cl :expressions-types)
  (:export #:node #:node-p #:make-node #:node-parts #:node-operation #:node-operands #:node-kind
           #:node-low #:node-high #:node-role #:node-is-literal #:node-is-vague #:node-other
           #:node-is-dropped #:node-binds #:node-binds-first #:list-children
           #:scope-name #:make-scope-name #:scope-name-text #:scope-name-kind
           #:scope-name-changes #:scope-name-is-frozen #:scope-name-is-hidden #:scope-name-low
           #:scope-name-high
           #:parameter #:make-parameter #:parameter-mode #:parameter-name #:parameter-kind
           #:routine #:make-routine #:routine-name #:routine-parameters #:routine-result
           #:routine-body #:routine-prints #:routine-promise
           #:draft #:make-draft #:draft-items #:draft-tables #:draft-arguments #:draft-start
           #:draft-body #:draft-messages #:draft-second-reactor
           #:messages #:make-messages #:messages-source #:messages-name #:messages-count
           #:messages-kind
           #:second-reactor #:make-second-reactor #:second-reactor-states #:second-reactor-bound
           #:second-reactor-lines
           #:make-growing #:add-item #:copy-growing #:list-every-node))

(in-package :expressions-nodes)

;; The parts are texts and nodes. The operation names what the model does with the operands.
(defstruct (node (:constructor build-node))
  parts
  operation
  operands
  kind
  low
  high
  role
  is-literal
  is-vague
  ;; A node that the reducer put in this place.
  other
  is-dropped
  (binds '())
  binds-first)

(defun make-node (parts operation operands &key kind low high role is-literal is-vague)
  (build-node :parts parts
              :operation operation
              :operands operands
              :kind kind
              :low (or low 0)
              :high (or high 0)
              :role role
              :is-literal is-literal
              :is-vague is-vague))

(defun list-children (node)
  (cond
    ((node-is-dropped node) '())
    ((node-other node) (list (node-other node)))
    (t (remove-if-not #'node-p (node-parts node)))))

(defstruct (scope-name (:constructor build-scope-name))
  text
  kind
  changes
  is-frozen
  is-hidden
  low
  high)

(defun make-scope-name (text kind &key changes low high)
  (let ((is-number (is-number-kind kind)))
    (build-scope-name :text text
                      :kind kind
                      :changes changes
                      :low (if (and (null low) is-number) (kind-low kind) low)
                      :high (if (and (null high) is-number) (kind-high kind) high))))

;; The mode is "", "copy" or "change".
(defstruct (parameter (:constructor make-parameter (mode name kind)))
  mode
  name
  kind)

(defstruct routine
  name
  parameters
  result
  body
  prints
  promise)

;; The message is made by the source from each number from 0 to the count.
(defstruct messages
  source
  name
  count
  kind)

;; Each state is a list of its name, its kind and the node of its first value.
(defstruct second-reactor
  states
  bound
  lines)

(defun make-growing ()
  (make-array 8 :adjustable t :fill-pointer 0))

(defun add-item (item growing)
  (vector-push-extend item growing)

  item)

(defun copy-growing (growing)
  (let ((copy (make-growing)))
    (loop for item across growing
          do (add-item item copy))

    copy))

;; A table is a name and the node of its value, an argument a name and its kind.
(defstruct draft
  (items (make-growing))
  (tables (make-growing))
  (arguments '())
  (start "")
  (body '())
  messages
  second-reactor)

(defun list-first-nodes (draft)
  (let ((second-reactor (draft-second-reactor draft)))
    (append (draft-body draft)
            (coerce (draft-items draft) 'list)
            (when second-reactor
              (append (second-reactor-lines second-reactor)
                      (mapcar #'third (second-reactor-states second-reactor))
                      (list (messages-source (draft-messages draft))))))))

(defun list-every-node (draft)
  "All nodes, level by level."
  (let ((waiting (make-growing)))
    (dolist (node (list-first-nodes draft))
      (add-item node waiting))

    (loop for place from 0
          while (< place (length waiting))
          do (dolist (child (list-children (aref waiting place)))
               (add-item child waiting)))

    (coerce waiting 'list)))
