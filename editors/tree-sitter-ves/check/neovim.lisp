;;;; Indents as Neovim works them out from the captures of the query.

(defpackage :ves-editors/neovim
  (:use :cl :ves-base :ves-editors/trees :ves-editors/queries :ves-editors/folding)
  (:export #:read-indented #:find-query-indent))

(in-package :ves-editors/neovim)

(defparameter *step* 4)

(defstruct indented
  "A source with its tree, whose nodes carry the captures of the indent query."
  text rows root)

(defun group-captures (captures)
  "The captures of each match, by the pattern and the match."
  (let ((matches (make-hash-table :test 'equal)))
    (dolist (capture captures matches)
      (push capture (gethash (cons (capture-pattern capture) (capture-match capture)) matches)))))

(defun match-holds (setting captures text)
  (every (lambda (capture)
           (holds-for setting
                      (capture-name capture)
                      (decode-text (subseq text (capture-start capture) (capture-end capture)))))
         captures))

(defun list-held-captures (captures settings text)
  "The captures of the matches that count, each with the opening of its pattern."
  (loop for match being the hash-values of (group-captures captures)
        for setting = (svref settings (capture-pattern (first match)))
        when (match-holds setting match text)
          append (loop for capture in match
                       collect (cons capture (indent-setting-opening setting)))))

(defun place-key (start end kind)
  (list start end kind))

(defun mark-nodes (nodes held)
  "Puts the captures on the nodes that cover the same letters under the same name."
  (let ((places (make-hash-table :test 'equal)))
    (loop for (capture . opening) in held
          do (push (cons (capture-name capture) opening)
                   (gethash (place-key (capture-start capture)
                                       (capture-end capture)
                                       (capture-kind capture))
                            places)))

    (loop for node across nodes
          for found = (gethash (place-key (tree-node-start node)
                                          (tree-node-end node)
                                          (tree-node-kind node))
                               places)
          do (setf (tree-node-captures node) (mapcar #'car found))
             (setf (tree-node-opening node)
                   (cdr (assoc "indent.align" found :test #'string=))))))

(defun read-indented (parser settings text)
  "Asks for the tree and the captures of a source. The parser has read the indent query."
  (let ((held (list-held-captures (list-captures parser text) settings text))
        (nodes (read-tree parser text)))
    (mark-nodes nodes held)
    (make-indented :text text :rows (make-rows text) :root (svref nodes 0))))

(defun has-capture (node name)
  (member name (tree-node-captures node) :test #'string=))

(defun row-of (indented place)
  (find-row (indented-rows indented) place))

(defun read-row (indented number)
  "The text of a line without its end."
  (let* ((rows (indented-rows indented))
         (start (row-start rows number))
         (end (if (< (1+ number) (rows-count rows))
                  (1- (row-start rows (1+ number)))
                  (length (indented-text indented)))))
    (decode-text (subseq (indented-text indented) start end))))

(defun find-deepest (node place)
  "The innermost node that covers the letter at a place."
  (loop for inner = (find-if (lambda (child)
                               (and (<= (tree-node-start child) place)
                                    (>= (tree-node-end child) (1+ place))
                                    (> (tree-node-end child) (tree-node-start child))))
                             (tree-node-children node))
        while inner
        do (setf node inner))

  node)

(defun find-row-above (indented number)
  "The nearest line above that is not blank, or the first one."
  (loop for above from (1- number) downto 1
        unless (is-blank (read-row indented above))
          return above
        finally (return 0)))

(defun find-last-node-above (indented number)
  (let* ((above (find-row-above indented number))
         (line (string-right-trim '(#\Space #\Tab #\Return) (read-row indented above)))
         (start (row-start (indented-rows indented) above)))
    (find-deepest (indented-root indented) (+ start (length line) -1))))

(defun find-first-node (indented number)
  "The node Neovim starts from. For an empty line it is the last one of the line above."
  (let ((line (read-row indented number))
        (start (row-start (indented-rows indented) number)))
    (if (is-blank line)
        (let ((node (find-last-node-above indented number)))
          (if (has-capture node "indent.end")
              (find-deepest (indented-root indented) start)
              node))
        (find-deepest (indented-root indented) (+ start (find-indent line))))))

(defun find-opening-column (indented node)
  "The column of the child that opens a node, or NIL when its line ends there."
  (let* ((opening (find (tree-node-opening node) (tree-node-children node)
                        :key #'tree-node-kind :test #'string=))
         (number (row-of indented (tree-node-start opening)))
         (row-start (row-start (indented-rows indented) number))
         (rest (subseq (read-row indented number) (- (tree-node-end opening) row-start))))
    (unless (string= "" (remove-if (lambda (letter)
                                     (or (char= letter #\Space)
                                         (find letter (tree-node-kind opening))))
                                   rest))
      (- (tree-node-start opening) row-start))))

(defun keeps-own-indent (node first last number)
  "Whether the line stands in a node that leaves its lines alone, such as a text."
  (and (not (has-capture node "indent.begin"))
       (has-capture node "indent.auto")
       (< first number)
       (<= number last)))

(defun find-align-column (indented node)
  "The column behind the bracket that a node opens with, if text follows it on its line."
  (when (has-capture node "indent.align")
    (let ((column (find-opening-column indented node)))
      (and column (1+ column)))))

(defun count-steps (node first last number)
  "How many steps a node on these lines indents line number by, or NIL if it has no say in it."
  (cond ((= first number)
         (and (has-capture node "indent.branch") -1))
        ((/= first last)
         (let ((count (count-if (lambda (name) (has-capture node name))
                                '("indent.begin" "indent.align"))))
           (and (plusp count) count)))))

(defun find-query-indent (indented number)
  "The indent of line number, counted from 0, or NIL where the line keeps its own.
Of the nodes that start on one line only the innermost with a say counts."
  (loop with indent = 0
        with done = '()
        for node = (find-first-node indented number) then (tree-node-parent node)
        while node
        do (let ((first (row-of indented (tree-node-start node)))
                 (last (row-of indented (tree-node-end node))))
             (when (keeps-own-indent node first last number)
               (return nil))

             (unless (member first done)
               (let ((column (and (/= first last)
                                  (/= first number)
                                  (find-align-column indented node)))
                     (steps (count-steps node first last number)))
                 (when column
                   (return column))

                 (when steps
                   (push first done)
                   (incf indent (* steps *step*))))))
        finally (return indent)))
