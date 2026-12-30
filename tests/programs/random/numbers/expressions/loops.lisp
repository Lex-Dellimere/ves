;;;; Picks loops: the lists they walk, and reduce, collect and the reduce function.

(in-package :expressions-writer)

;; A list to loop over: its node, the pattern, the names that a round binds and the one that may
;; not change meanwhile.
(defstruct (walked (:constructor make-walked (items pattern bound &optional frozen)))
  items
  pattern
  bound
  frozen)

(defun write-high-end (writer depth)
  (if (is-likely writer 0.6d0)
      (write-literal writer (draw-from writer 0 6))
      (let ((inner (write-number writer (1- depth) (lambda (low high)
                                                     (declare (ignore high))
                                                     (>= low 0)))))
        (if (or (not inner) (node-is-literal inner))
            (write-literal writer 4)
            (let ((size (draw-from writer 1 7)))
              (make-node (list "(" inner (format nil " % ~d)" size))
                         'work-remainder
                         (list inner size)
                         :low 0
                         :high (1- size)))))))

(defun write-index-name (writer name low high)
  (make-scope-name name (writer-usize writer) :low low :high high))

(defun write-range-walk (writer depth)
  (let* ((low (write-literal writer (pick writer '(0 0 1 2 5))))
         (high (write-high-end writer depth))
         (name (new-name writer "at_"))
         (end (max (node-low low) (node-high high)))
         (bound (write-index-name writer name (node-low low) end)))
    (make-walked (make-node (list low ".." high) 'work-range-rounds (list low high name))
                 name
                 (list bound))))

(defun write-fixed-walk (writer)
  (let ((name (new-name writer "at_")))
    (make-walked (make-node (list "1..3") 'work-fixed-rounds (list name '(1 2 3)))
                 name
                 (list (write-index-name writer name 1 3)))))

(defun make-item-name (name found)
  (make-scope-name name (kind-item (node-kind found))))

(defun write-zip-walk (writer found other item)
  (let ((second-item (new-name writer "item_")))
    (make-walked (make-node (list "zip(" found ", " other ")")
                            'work-zip-rounds
                            (list found other item second-item))
                 (format nil "(~a, ~a)" item second-item)
                 (list (make-item-name item found) (make-item-name second-item other))
                 (find-held found))))

(defun write-numbered-walk (writer found item)
  (let ((index-name (new-name writer "at_")))
    (make-walked (make-node (list "enumerate(" found ")")
                            'work-numbered-rounds
                            (list found index-name item))
                 (format nil "(~a, ~a)" index-name item)
                 (list (write-index-name writer index-name 0 (1- (kind-count (node-kind found))))
                       (make-item-name item found))
                 (find-held found))))

(defun choose-zipped (writer found depth)
  "Another part of the same list, at least as long, or NIL."
  (when (is-likely writer 0.2d0)
    (let ((other (choose-place writer
                               (lambda (kind)
                                 (and (eq (kind-form kind) :array)
                                      (>= (kind-count kind) (kind-count (node-kind found)))))
                               depth)))
      (when (and other (eq (find-held other) (find-held found)))
        other))))

(defun write-list-walk (writer found depth)
  (let* ((item (new-name writer "item_"))
         (other (choose-zipped writer found depth)))
    (cond
      (other (write-zip-walk writer found other item))
      ((is-likely writer 0.3d0) (write-numbered-walk writer found item))
      (t (make-walked (make-node (list found) 'work-item-rounds (list found item))
                      item
                      (list (make-item-name item found))
                      (find-held found))))))

(defun write-walk (writer depth)
  (if (< (draw-roll writer) 0.6d0)
      (write-range-walk writer depth)
      (let ((found (choose-place writer #'is-list-kind depth)))
        (if found
            (write-list-walk writer found depth)
            (write-fixed-walk writer)))))

(defun write-in-loop (writer bound frozen write)
  "What write gives with the names of a loop in sight, and the walked list held still."
  (let ((mark (mark-scope writer))
        (mode (writer-mode writer))
        (was-frozen (and frozen (scope-name-is-frozen frozen))))
    (dolist (held bound)
      (add-name writer held))

    (incf (mode-loops mode))
    (when frozen
      (setf (scope-name-is-frozen frozen) t))

    (let ((made (funcall write)))
      (when frozen
        (setf (scope-name-is-frozen frozen) was-frozen))

      (decf (mode-loops mode))
      (forget-names writer mark)

      made)))

(defun bind-body (body bound)
  (setf (node-binds body) (mapcar #'scope-name-text bound))
  (setf (node-binds-first body) t))

(defun write-body (writer kind depth room)
  "A block of a few lines that ends in a value of the kind."
  (let* ((mark (mark-scope writer))
         (lines (write-statements writer (draw-from writer 0 2) (1- room) (1- depth)))
         (last-node (write-whole writer kind (1- depth) (1- room))))
    (forget-names writer mark)

    (write-block lines last-node kind)))

(defun write-reduce-node (walked kind total first-value body)
  (let ((is-record (eq (kind-form kind) :record)))
    (make-node (list (format nil "for ~a in " (walked-pattern walked))
                     (walked-items walked)
                     (format nil ", reduce ~a: ~a = ~:[~;(~]" total (kind-name kind) is-record)
                     first-value
                     (format nil "~:[~;)~] " is-record)
                     body)
               'work-reduce
               (list (walked-items walked) first-value body total)
               :kind kind)))

(defun write-reduce (writer kind depth room)
  (let* ((walked (write-walk writer depth))
         (first-value (write-value writer kind (1- depth)))
         (total (new-name writer "total_"))
         (bound (append (walked-bound walked) (list (make-scope-name total kind))))
         (body (write-in-loop writer
                              bound
                              (walked-frozen walked)
                              (lambda ()
                                (write-body writer kind depth room)))))
    (bind-body body bound)

    (write-reduce-node walked kind total first-value body)))

(defun write-collect (writer kind depth room)
  (let* ((name (new-name writer "at_"))
         (count (kind-count kind))
         (bound (list (write-index-name writer name 0 (1- count))))
         (body (write-in-loop writer
                              bound
                              nil
                              (lambda ()
                                (write-body writer (kind-item kind) depth room)))))
    (bind-body body bound)

    (make-node (list (format nil "for ~a in 0..~d, collect " name (1- count)) body)
               'work-collect
               (list count name body)
               :kind kind)))

(defun list-first-parts (kind first-value)
  "The first total of a reduce function, with its type when it is a number."
  (if (is-number-kind kind)
      (list "(" first-value (format nil " as ~a)" (kind-name kind)))
      (list first-value)))

(defun write-reduce-call (writer kind depth)
  (let* ((count (draw-from writer 1 6))
         (first-value (write-value writer kind (1- depth)))
         (total (new-name writer "total_"))
         (mark (mark-scope writer)))
    (add-name writer (make-scope-name total kind))

    (multiple-value-bind (node name)
        (write-function-argument writer
                                 (writer-usize writer)
                                 kind
                                 (1- depth)
                                 :low 0
                                 :high count)
      (forget-names writer mark)

      (make-node (append (list (format nil "reduce(0..~d, " count))
                         (list-first-parts kind first-value)
                         (list (format nil ", (~a, ~a) -> " total name) node ")"))
                 'work-reduce-range
                 (list count first-value node total name)
                 :kind kind))))
