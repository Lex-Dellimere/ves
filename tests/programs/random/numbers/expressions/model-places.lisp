;;;; Places that the model reads and writes: a name and the steps to a field, item or part of it.

(in-package :expressions-model)

(defun follow-part (step value state)
  (destructuring-bind (first-node last-node) (rest step)
    (let* ((start (run-node first-node state))
           (last-index (run-node last-node state)))
      (when (or (< start 0) (>= last-index (length value)) (> start (1+ last-index)))
        (fail 504))

      (values (cons start (1+ last-index)) (subseq value start (1+ last-index))))))

(defun follow-step (step value state)
  "The place of the step, which is an index or the ends of a part, and what stands there."
  (ecase (first step)
    (:field (values (second step) (svref value (second step))))
    (:item (let ((index (run-node (second step) state)))
             (unless (< -1 index (length value))
               (fail 504))

             (values index (svref value index))))
    (:part (follow-part step value state))))

(defun find-way (held steps state)
  "The way to a place and what stands there."
  (let ((value (read-state state (scope-name-text held)))
        (way '()))
    (dolist (step steps)
      (multiple-value-bind (place inner) (follow-step step value state)
        (push place way)
        (setf value inner)))

    (values (nreverse way) value)))

(defun find-place (node state)
  (destructuring-bind (held steps holders) (node-operands node)
    (declare (ignore holders))

    (find-way held steps state)))

(defun put-part (value way new)
  (destructuring-bind (start . stop) (first way)
    (concatenate 'simple-vector
                 (subseq value 0 start)
                 (put-in (subseq value start stop) (rest way) new)
                 (subseq value stop))))

(defun put-in (value way new)
  "A copy of the value with the new one at the end of the way."
  (cond
    ((null way) new)
    ((consp (first way)) (put-part value way new))
    (t (let ((copy (copy-seq value))
             (place (first way)))
         (setf (svref copy place) (put-in (svref value place) (rest way) new))

         copy))))

(defun check-order (record way one two)
  "The rule of a record on the way, of which the field one may not be larger than two."
  (dolist (place way)
    (setf record (if (consp place)
                     (subseq record (car place) (cdr place))
                     (svref record place))))

  (when (> (svref record one) (svref record two))
    (fail 417)))

(defun write-place (node state way value)
  (destructuring-bind (held steps holders) (node-operands node)
    (declare (ignore steps))

    (let ((name (scope-name-text held)))
      (set-name state name (put-in (read-local state name) way value))

      (loop for (size one . two) in holders
            do (check-order (read-local state name) (subseq way 0 size) one two)))))

(defun work-read-place (state held steps holders)
  (declare (ignore holders))

  (nth-value 1 (find-way held steps state)))

(defun work-exchange (state one two)
  (multiple-value-bind (first-way first-value) (find-place one state)
    (multiple-value-bind (second-way second-value) (find-place two state)
      (write-place one state first-way second-value)
      (write-place two state second-way first-value)))

  nil)
