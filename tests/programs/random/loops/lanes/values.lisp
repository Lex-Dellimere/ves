;;;; Draws the values that a loop of lanes reads, adds and tests.

(defpackage :lanes-values
  (:use :cl :ves-base :word-model :lanes-nodes)
  (:import-from :numbers-model #:list-open-marks)
  (:export #:writer #:make-loop-writer #:writer-chance #:writer-kinds #:writer-names #:add-name
           #:pick #:below #:draw-constant #:draw-value #:draw-given #:draw-test #:draw-meeting
           #:draw-product #:as-type))

(in-package :lanes-values)

(defparameter *unsigned-types* '("u8" "u16" "u32" "u64"))

(defparameter *tests* '("<" "<=" ">" ">=" "==" "!="))

(defstruct writer
  "Makes the nodes of one loop. The kinds are those of its lists, and the names are those that a
node may read."
  chance
  kinds
  (names '()))

(defun make-loop-writer (chance has-lists)
  (make-writer :chance chance
               :kinds (when has-lists
                        (choose-some chance *type-names* (draw-range chance 1 4)))))

(defun add-name (writer name)
  (setf (writer-names writer) (append (writer-names writer) (list name))))

(defun pick (writer &rest choices)
  (choose (writer-chance writer) choices))

(defun below (writer limit)
  (draw-below (writer-chance writer) limit))

(defun has-lanes (source kind)
  "Whether vector loops can turn one type into the other."
  (not (or (and (string= kind "u64") (is-signed source))
           (and (string= source "u64") (string= kind "i64")))))

(defun source-for (writer kind kinds)
  "One of the kinds, most of the time one that vector loops can turn into the wanted kind."
  (let ((good (remove-if-not (lambda (one) (has-lanes one kind)) kinds)))
    (choose (writer-chance writer)
            (if (and good (plusp (below writer 12)))
                good
                kinds))))

(defun as-type (node kind)
  (if (string= (node-kind node) kind)
      node
      (new-node "wrap" kind node)))

(defun draw-constant (writer kind)
  (let* ((low (find-least kind))
         (high (find-most kind))
         (value (pick writer 0 1 2 3 5 100 127 128 255 1000 40000 low high (1- high))))
    (when (zerop (below writer 3))
      (setf value (draw-bits (writer-chance writer) (find-width kind))))

    (new-node "number" kind (cut-number value kind))))

(defun draw-item (writer kind)
  (let* ((is-same (and (member kind (writer-kinds writer) :test #'string=)
                       (plusp (below writer 2))))
         (source (if is-same
                     kind
                     (source-for writer kind (writer-kinds writer)))))
    (new-node "item" source (below writer *margin*))))

(defun draw-name (writer kind)
  (let* ((names (writer-names writer))
         (wanted (source-for writer kind (mapcar #'node-kind names))))
    (choose (writer-chance writer)
            (remove-if-not (lambda (name) (string= (node-kind name) wanted)) names))))

(defun draw-leaf (writer kind)
  (let* ((way (below writer 10))
         (is-slow (notany (lambda (one) (has-lanes one kind)) (writer-kinds writer))))
    (cond
      ((and (< way 6)
            (writer-kinds writer)
            (not (and is-slow (plusp (below writer 12)))))
       (as-type (draw-item writer kind) kind))
      ((or (< way 8) (null (writer-names writer)))
       (new-node "counter" kind))
      (t (as-type (draw-name writer kind) kind)))))

(defun draw-end (writer kind one)
  "The smaller or the larger of a value and one end of its type."
  (let ((low (find-least kind))
        (high (find-most kind)))
    (destructuring-bind (word . end)
        (pick writer (cons "min" low) (cons "max" high) (cons "min" high) (cons "max" low))
      (new-node word kind one (new-node "number" kind end)))))

(defun draw-widened (writer kind source inside way)
  "What folds around a value that comes from a narrower unsigned type."
  (if (= way 6)
      (new-node ">>" kind inside (new-node "number" "u8" (find-width source)))
      (let ((low (find-least kind))
            (high (find-most kind)))
        (destructuring-bind (word . end)
            (pick writer (cons "min" high) (cons "max" low) (cons "max" 0)
                  (cons "min" (ash 1 (find-width source))))
          (new-node word kind inside (new-node "number" kind (cut-number (min end high) kind)))))))

(defun draw-narrowed (writer kind one way)
  (let ((narrow (remove-if-not (lambda (other) (< (find-width other) (find-width kind)))
                               *unsigned-types*)))
    (if narrow
        (let* ((source (choose (writer-chance writer) narrow))
               (inside (new-node "wrap" kind (as-type one source))))
          (draw-widened writer kind source inside way))
        (new-node "-%" kind one one))))

(defun draw-folded (writer kind)
  "A value that folds to a number or to one of its sides and keeps a wide range."
  (let* ((one (draw-leaf writer kind))
         (way (below writer 8)))
    (cond
      ((< way 3) (new-node (pick writer "-%" "-%" "^") kind one one))
      ((= way 3) (new-node (pick writer "&" "*%") kind one (new-node "number" kind 0)))
      ((= way 4)
       (new-node "|" kind one (new-node "number" kind (cut-number *word-most* kind))))
      ((= way 5) (draw-end writer kind one))
      (t (draw-narrowed writer kind one way)))))

(defun draw-second (writer kind depth)
  (let ((way (below writer 12)))
    (cond
      ((< way 4) (draw-constant writer kind))
      ((< way 6) (draw-folded writer kind))
      (t (draw-value writer kind depth)))))

(defun combine-values (writer kind depth way one two)
  (cond
    ((< way 4) (new-node (pick writer "+%" "-%" "*%") kind one two))
    ((< way 6) (new-node (pick writer "&" "|" "^") kind one two))
    ((< way 8)
     (let ((by (new-node "number" "u8" (below writer (find-width kind)))))
       (new-node (pick writer "<<" ">>") kind one by)))
    ((= way 8)
     (let ((other (if (zerop (below writer 3))
                      (draw-folded writer kind)
                      two)))
       (new-node (pick writer "min" "max") kind one other)))
    ((= way 9) (new-node (pick writer "+|" "-|") kind one two))
    (t (let ((source (source-for writer kind *type-names*)))
         (new-node "wrap" kind (draw-value writer source (1- depth)))))))

(defun draw-value (writer kind depth)
  (if (or (zerop depth) (zerop (below writer 4)))
      (draw-leaf writer kind)
      (let ((way (below writer 13)))
        (if (= way 12)
            (draw-folded writer kind)
            (let* ((one (draw-value writer kind (1- depth)))
                   (two (draw-second writer kind (1- depth))))
              (combine-values writer kind depth way one two))))))

(defun draw-shifted-meeting (writer kind inside nothing)
  (let* ((same-value (new-node (pick writer "-%" "+%" "|" "^") kind inside nothing))
         (distance (if (zerop (below writer 3))
                       (below writer (find-width kind))
                       (below writer 8)))
         (by (new-node "number" "u8" distance)))
    (new-node (pick writer ">>" ">>" ">>" "<<") kind same-value by)))

(defun draw-meeting-kinds (writer)
  "A type below 64 bits and a wider one."
  (let* ((chance (writer-chance writer))
         (source (choose chance (remove-if-not (lambda (kind) (< (find-width kind) 64))
                                               *type-names*)))
         (wider (remove-if-not (lambda (kind) (> (find-width kind) (find-width source)))
                               *type-names*)))
    (values source (choose chance wider))))

(defun draw-meeting (writer)
  "A narrow value inside a wider type, beside one that folds."
  (multiple-value-bind (source kind) (draw-meeting-kinds writer)
    (let* ((inside (new-node "wrap" kind (as-type (draw-leaf writer source) source)))
           (word (pick writer "max" "max" "max" "max" "min" "min" "+%" "-%" "&" "|" "^" "+|"))
           (same (draw-leaf writer kind))
           (nothing (new-node (pick writer "-%" "^") kind same same)))
      (if (zerop (below writer 4))
          (draw-shifted-meeting writer kind inside nothing)
          (let* ((other (if (plusp (below writer 2))
                            nothing
                            (draw-folded writer kind)))
                 (parts (list inside other)))
            (apply #'new-node
                   word
                   kind
                   (if (plusp (below writer 4)) parts (reverse parts))))))))

(defun draw-given (writer kind)
  "A value of the kind that a total takes in."
  (if (zerop (below writer 4))
      (as-type (draw-meeting writer) kind)
      (let* ((source (source-for writer kind *type-names*))
             (depth (below writer 3)))
        (as-type (draw-value writer source depth) kind))))

(defun draw-factor (writer)
  (let* ((kind (choose (writer-chance writer) '("u8" "u16" "i8" "i16" "u32" "i32")))
         (depth (below writer 2)))
    (draw-value writer kind depth)))

(defun draw-product (writer kind)
  (let* ((one (draw-factor writer))
         (two (draw-factor writer))
         (slow (if (or (is-signed (node-kind one)) (is-signed (node-kind two))) "u64" "i64"))
         (between (source-for writer kind (remove slow *type-names* :test #'string=))))
    (as-type (new-node "product" between one two) kind)))

(defun draw-test (writer)
  (let* ((chance (writer-chance writer))
         (kind (choose chance *type-names*))
         (one (draw-value writer kind (below writer 2)))
         (two (if (plusp (below writer 3))
                  (draw-constant writer kind)
                  (draw-value writer kind 1)))
         (marks (if (is-word two "number")
                    (list-open-marks (find-least kind)
                                     (find-most kind)
                                     (first (node-parts two)))
                    *tests*)))
    (new-node "test" "bool" (choose chance marks) one two)))
