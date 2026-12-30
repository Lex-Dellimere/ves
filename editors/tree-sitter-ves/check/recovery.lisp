;;;; Counts the entries outside the damage that no longer parse whole.

(defpackage :ves-editors/recovery
  (:use :cl :ves-base :ves-editors/trees :ves-editors/damage)
  (:export #:measure-loss))

(in-package :ves-editors/recovery)

(defparameter *item-bodies* '("source_file" "module_body" "reactor_body"))

(defparameter *all-bodies*
  (append *item-bodies*
          '("block" "field_list" "case_list" "row_list" "state_list" "c_function_list" "claims")))

(defun is-one-of (kind kinds)
  (member kind kinds :test #'string=))

(defun is-entry (node bodies)
  "Whether the node stands alone in one of these bodies."
  (let ((parent (tree-node-parent node))
        (kind (tree-node-kind node)))
    (and (tree-node-is-named node)
         parent
         (is-one-of (tree-node-kind parent) bodies)
         (or (string= kind "block") (not (is-one-of kind bodies))))))

(defun has-line-end (source start end)
  (and (< start end) (find #\Newline source :start start :end end)))

(defun find-kept-place (source node damage)
  "How far an entry moved, or NIL when it does not end on a line before the damage or start on a
line behind it."
  (let* ((place (damage-place damage))
         (gone (damage-gone damage))
         (end-of-damage (+ place gone))
         (is-insertion (zerop gone)))
    (cond ((or (has-line-end source (tree-node-end node) place)
               (and is-insertion (< (tree-node-end node) place)))
           0)
          ((and (/= end-of-damage (length source))
                (>= (tree-node-start node) end-of-damage)
                (or is-insertion (has-line-end source end-of-damage (tree-node-start node))))
           (- (damage-came damage) gone)))))

(defun make-place (kind start end)
  (list kind start end))

(defun list-whole-places (nodes)
  "Where the named nodes without an error stand."
  (let ((places (make-hash-table :test 'equal)))
    (loop for node across nodes
          when (and (tree-node-is-named node) (not (tree-node-is-broken node)))
            do (setf (gethash (make-place (tree-node-kind node)
                                          (tree-node-start node)
                                          (tree-node-end node))
                              places)
                     t))

    places))

(defun count-loss (source nodes whole bodies damage)
  "How many entries stand outside the damage, and how many of them are lost."
  (let ((kept 0)
        (lost 0))
    (loop for node across nodes
          for move = (and (is-entry node bodies) (find-kept-place source node damage))
          when move
            do (incf kept)
               (unless (gethash (make-place (tree-node-kind node)
                                            (+ (tree-node-start node) move)
                                            (+ (tree-node-end node) move))
                                whole)
                 (incf lost)))

    (list kept lost)))

(defun measure-loss (parser source damage)
  "The kept and the lost entries, first for whole items and then for all entries."
  (let ((nodes (read-tree parser (encode-text source)))
        (whole (list-whole-places (read-tree parser (encode-text (damage-text damage))))))
    (loop for bodies in (list *item-bodies* *all-bodies*)
          collect (count-loss source nodes whole bodies damage))))
