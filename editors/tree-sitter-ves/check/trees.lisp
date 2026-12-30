;;;; Asks the running parser for errors, trees and what a query finds.

(defpackage :ves-editors/trees
  (:use :cl :ves-base :ves-editors/listings)
  (:export #:with-parser #:ask-parser #:ask-parser-lines #:find-first-error #:read-tree
           #:list-captures
           #:tree-node #:tree-node-start #:tree-node-end #:tree-node-is-named
           #:tree-node-is-missing #:tree-node-is-broken #:tree-node-field #:tree-node-kind
           #:tree-node-parent #:tree-node-children #:tree-node-captures #:tree-node-opening
           #:capture-start #:capture-end #:capture-pattern #:capture-match #:capture-name
           #:capture-kind))

(in-package :ves-editors/trees)

(defparameter *longest-answer* 60
  "The seconds after which the parser counts as stopped.")

(defstruct tree-node
  depth start end is-named is-missing is-broken field kind parent children captures opening)

(defstruct capture
  "A name that a pattern of the query gave to a node. match: tells the matches of a pattern apart."
  start end pattern match name kind)

(defmacro with-parser ((parser program) &body body)
  "Binds the running parser, which ends with the body."
  `(with-program (,parser (list ,program))
     ,@body))

(defun ends-answer (bytes)
  "Whether the last line is the dot that ends each answer."
  (let ((size (length bytes)))
    (and (>= size 2)
         (= (aref bytes (- size 1)) 10)
         (= (aref bytes (- size 2)) 46)
         (or (= size 2) (= (aref bytes (- size 3)) 10)))))

(defun read-piece (parser)
  (let ((piece (read-output-piece parser :seconds *longest-answer*)))
    (when (zerop (length piece))
      (error "the parser stopped"))

    piece))

(defun read-answer (parser)
  "The bytes before the line with the dot."
  (let ((pieces '()))
    (loop
      (push (read-piece parser) pieces)

      (when (= (aref (first pieces) (1- (length (first pieces)))) 10)
        (let ((answer (join-octets (reverse pieces))))
          (when (ends-answer answer)
            (return (subseq answer 0 (- (length answer) 2)))))))))

(defun ask-parser (parser order source &rest numbers)
  "Sends a request with the bytes of a source, and gives the bytes of the answer."
  (send-input parser (format nil "~A ~D~{ ~D~}~%" order (length source) numbers))

  (unless (zerop (length source))
    (send-input parser source))

  (read-answer parser))

(defun ask-parser-lines (parser order source &rest numbers)
  (split-lines (decode-text (apply #'ask-parser parser order source numbers))))

(defun find-first-error (parser source)
  "The place and kind of the first error as a text, or NIL."
  (first (ask-parser-lines parser "first" source)))

(defun read-fields (names listing start end)
  "The last two words of a line: the field or NIL, and the kind, which may hold spaces."
  (let* ((field-end (position 32 listing :start start :end end))
         (field (read-name names listing start field-end)))
    (values (if (string= field "-") nil field)
            (read-name names listing (1+ field-end) end))))

(defun parse-tree-node (names listing start end)
  (multiple-value-bind (depth start-place) (read-number listing start)
    (multiple-value-bind (node-start end-place) (read-number listing start-place)
      (multiple-value-bind (node-end marks) (read-number listing end-place)
        (multiple-value-bind (field kind) (read-fields names listing (+ marks 4) end)
          (make-tree-node :depth depth
                          :start node-start
                          :end node-end
                          :is-named (= (aref listing marks) (char-code #\n))
                          :is-missing (= (aref listing (+ marks 1)) (char-code #\m))
                          :is-broken (= (aref listing (+ marks 2)) (char-code #\e))
                          :field field
                          :kind kind))))))

(defun connect-nodes (nodes)
  "Gives each node its parent and its children. A listing has a parent before its children."
  (let ((above (make-array 64 :adjustable t :fill-pointer 0)))
    (loop for node across nodes
          do (setf (fill-pointer above) (tree-node-depth node))

             (when (plusp (fill-pointer above))
               (let ((parent (aref above (1- (fill-pointer above)))))
                 (setf (tree-node-parent node) parent)
                 (push node (tree-node-children parent))))

             (vector-push-extend node above))

    (loop for node across nodes
          do (setf (tree-node-children node) (nreverse (tree-node-children node))))

    nodes))

(defun read-tree (parser source)
  "Every node of the source as a vector, the root first."
  (let ((names (make-names))
        (listing (ask-parser parser "tree" source)))
    (connect-nodes
     (coerce (loop with size = (length listing)
                   for start = 0 then (1+ end)
                   while (< start size)
                   for end = (find-line-end listing start)
                   collect (parse-tree-node names listing start end))
             'vector))))

(defun parse-capture (names listing start end)
  (multiple-value-bind (node-start end-place) (read-number listing start)
    (multiple-value-bind (node-end pattern-place) (read-number listing end-place)
      (multiple-value-bind (pattern match-place) (read-number listing pattern-place)
        (multiple-value-bind (match name-place) (read-number listing match-place)
          (multiple-value-bind (name kind) (read-fields names listing name-place end)
            (make-capture :start node-start
                          :end node-end
                          :pattern pattern
                          :match match
                          :name name
                          :kind kind)))))))

(defun list-captures (parser source)
  "What the query that the parser read last finds in the source."
  (let ((names (make-names))
        (listing (ask-parser parser "captures" source)))
    (loop with size = (length listing)
          for start = 0 then (1+ end)
          while (< start size)
          for end = (find-line-end listing start)
          collect (parse-capture names listing start end))))
