;;;; Streams that make each item when it is asked for.

;; A stream is a function without arguments. It gives NIL at the end, or one cons of the item and
;; the stream of the items that follow.

(in-package :journal-power)

(defun empty-stream ()
  nil)

(defun stream-one (item)
  (lambda ()
    (cons item (function empty-stream))))

(defun map-lazily (function items)
  (lambda ()
    (when items
      (cons (funcall function (first items))
            (map-lazily function (rest items))))))

(defun append-stream (items make-next)
  "The items of the stream, and then those of the stream that make-next gives at that moment."
  (lambda ()
    (let ((pair (funcall items)))
      (if pair
          (cons (car pair) (append-stream (cdr pair) make-next))
          (funcall (funcall make-next))))))

(defun chain-streams (outer make-inner)
  "The items of the stream that make-inner gives for each item of outer, in turn."
  (lambda ()
    (let ((pair (funcall outer)))
      (when pair
        (funcall (append-stream (funcall make-inner (car pair))
                                (lambda () (chain-streams (cdr pair) make-inner))))))))
