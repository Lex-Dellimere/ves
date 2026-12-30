;;;; Picks values of every type, written inside an expression.

(in-package :expressions-writer)

(defun write-count-value (writer depth)
  (let ((count (or (write-number writer (1- depth) (lambda (low high)
                                                     (declare (ignore high))
                                                     (>= low 0)))
                   (write-literal writer 3))))
    (make-node (list "(" count " % 13)") 'work-remainder (list count 13) :low 0 :high 12)))

(defun is-plain-place (writer)
  (let ((mode (writer-mode writer)))
    (and (not (mode-in-table mode))
         (not (mode-in-secret mode)))))

(defun write-value (writer kind depth)
  (cond
    ((eq kind (writer-count-kind writer)) (write-count-value writer depth))
    ((is-number-kind kind) (write-fitting writer kind depth))
    ((eq (kind-form kind) :bool) (write-truth writer depth))
    (t (or (and (is-likely writer 0.08d0)
                (> depth 1)
                (not (eq (kind-form kind) :view))
                (is-plain-place writer)
                (write-generic writer kind depth))
           (write-composed writer kind depth)))))

(defun is-list-of (held item)
  (and (is-list-kind held)
       (is-same-kind (kind-item held) item)))

(defun choose-shorter-list (writer kind depth)
  "A list in sight of the same items, no longer than the kind holds."
  (choose-place writer
                (lambda (held)
                  (and (is-list-of held (kind-item kind))
                       (<= (kind-count held) (kind-count kind))))
                depth))

(defun write-list-node (start items end kind)
  (make-node (list-parts start items end) 'work-list (list items) :kind kind))

(defun write-view-value (writer kind depth)
  (or (choose-shorter-list writer kind depth)
      (let ((items (loop repeat (draw-from writer 1 (min 3 (kind-count kind)))
                         collect (write-value writer (kind-item kind) (1- depth)))))
        (write-list-node "[" items "]" kind))))

(defun write-held-value (writer kind depth)
  (when (is-likely writer (if (> depth 0) 0.6d0 0.9d0))
    (choose-place writer (lambda (held) (is-same-kind held kind)) depth)))

(defun write-called-value (writer kind depth)
  (when (and (> depth 1) (is-likely writer 0.4d0))
    (let ((usable (list-callable writer (lambda (result) (is-same-kind result kind)))))
      (when (has-items usable)
        (write-call writer (pick writer usable) depth)))))

(defun write-composed (writer kind depth)
  "A list, record, tuple or case of a choice."
  (if (eq (kind-form kind) :view)
      (write-view-value writer kind depth)
      (or (write-held-value writer kind depth)
          (write-called-value writer kind depth)
          (write-built-value writer kind depth))))

(defun write-built-value (writer kind depth)
  (case (kind-form kind)
    (:record (write-record-value writer kind depth))
    (:tuple (write-tuple-value writer kind depth))
    (:array (if (kind-plain kind)
                (write-named-array writer kind depth)
                (write-array-value writer kind depth)))
    (:bounded (write-bounded-value writer kind depth))
    (t (or (write-found-value writer kind depth)
           (write-case-value writer kind depth)))))

(defun write-rule-end (word picker left right field)
  (make-node (list (format nil "~a([" word) left ", " right "])")
             'work-extreme
             (list picker (list left right))
             :kind field
             :low (kind-low field)
             :high (kind-high field)))

(defun write-typed-end (node field)
  "A literal with its type, since two literals in min and max have none."
  (make-node (list "(" node (format nil " as ~a)" (kind-name field)))
             'work-pass
             (list node)
             :kind field
             :low (kind-low field)
             :high (kind-high field)))

(defun order-fields (values kind rule)
  "Puts the smaller of the two fields of the rule first."
  (destructuring-bind (one . two) rule
    (let ((left (svref values one))
          (right (svref values two))
          (field (cdr (nth one (kind-fields kind)))))
      (when (and (node-is-literal left) (node-is-literal right))
        (setf left (write-typed-end left field)))

      (setf (svref values one) (write-rule-end "min" 'min left right field))
      (setf (svref values two) (write-rule-end "max" 'max left right field)))))

(defun list-field-parts (kind nodes)
  (append (list (format nil "~a { " (kind-name kind)))
          (loop for (name) in (kind-fields kind)
                for node in nodes
                for index from 0
                when (plusp index)
                  collect ", "
                collect (format nil "~a = " name)
                collect node)
          (list " }")))

(defun write-record-value (writer kind depth)
  (let ((values (coerce (loop for (nil . field) in (kind-fields kind)
                              collect (write-value writer field (1- depth)))
                        'simple-vector))
        (rule (kind-rule kind)))
    (when (and rule (is-likely writer 0.97d0))
      (order-fields values kind rule))

    (let ((nodes (coerce values 'list)))
      (make-node (list-field-parts kind nodes) 'work-record (list nodes rule) :kind kind))))

(defun write-tuple-value (writer kind depth)
  (let ((items (loop for item in (kind-items kind)
                     collect (write-value writer item (1- depth)))))
    (write-list-node "(" items ")" kind)))

(defun write-named-array (writer kind depth)
  (let ((inner (write-value writer (kind-plain kind) depth)))
    (make-node (list "(" inner (format nil " as ~a)" (kind-name kind)))
               'work-pass
               (list inner)
               :kind kind)))

(defun write-mapped-list (writer kind source depth)
  (multiple-value-bind (body name)
      (write-function-argument writer
                               (kind-item (node-kind source))
                               (kind-item kind)
                               (1- depth))
    (make-node (list "map(" source (format nil ", (~a) -> " name) body ")")
               'work-map
               (list source name body)
               :kind kind)))

(defun write-mapped-range (writer kind depth)
  (let ((count (kind-count kind)))
    (multiple-value-bind (body name)
        (write-function-argument writer
                                 (writer-usize writer)
                                 (kind-item kind)
                                 (1- depth)
                                 :low 0
                                 :high (1- count))
      (make-node (list (format nil "map(0..~d, (~a) -> " (1- count) name) body ")")
                 'work-map-range
                 (list count name body)
                 :kind kind))))

(defun write-array-value (writer kind depth)
  (let ((source (when (and (is-likely writer 0.4d0) (> depth 0))
                  (choose-place writer
                                (lambda (held)
                                  (and (eq (kind-form held) :array)
                                       (= (kind-count held) (kind-count kind))))
                                (1- depth)))))
    (cond
      (source (write-mapped-list writer kind source depth))
      ((or (is-likely writer 0.4d0) (> (kind-count kind) 8))
       (write-mapped-range writer kind depth))
      (t (let ((items (loop repeat (kind-count kind)
                            collect (write-value writer (kind-item kind) (1- depth)))))
           (write-list-node "[" items "]" kind))))))

(defun write-test-argument (writer word found depth)
  "A function of the items of a list that says yes or no, after the word and the list."
  (multiple-value-bind (test name)
      (write-function-argument writer (kind-item (node-kind found)) *bool-kind* (1- depth))
    (values (list (format nil "~a(" word) found (format nil ", (~a) -> " name) test ")")
            test
            name)))

(defun write-bounded-value (writer kind depth)
  (let ((found (choose-shorter-list writer kind (1- depth))))
    (if (and found (> depth 0) (is-likely writer 0.6d0))
        (multiple-value-bind (parts test name) (write-test-argument writer "keep" found depth)
          (make-node parts 'work-keep (list found test name) :kind kind))
        (make-node (list "Bounded()") 'work-empty '() :kind kind))))

(defun write-found-value (writer kind depth)
  "A Maybe from find, or NIL."
  (when (and (eql (search "Maybe" (kind-name kind)) 0)
             (> depth 0)
             (is-likely writer 0.4d0))
    (let* ((item (cdr (first (kind-cases kind))))
           (found (choose-place writer (lambda (held) (is-list-of held item)) (1- depth))))
      (when found
        (multiple-value-bind (test name)
            (write-function-argument writer item *bool-kind* (1- depth))
          (make-node (list "find(" found (format nil ", (~a) -> " name) test ")")
                     'work-find
                     (list found test name)
                     :kind kind))))))

(defun write-case-value (writer kind depth)
  (destructuring-bind (case-name . held) (pick writer (kind-cases kind))
    (if (not held)
        (make-node (list case-name) 'work-case (list case-name nil) :kind kind)
        (let ((node (write-value writer held (1- depth))))
          (make-node (list (format nil "~a(" case-name) node ")")
                     'work-case
                     (list case-name node)
                     :kind kind)))))

(defun write-ranged (parts operation operands kind)
  "A node whose range is that of the kind, when it holds numbers."
  (let ((is-number (is-number-kind kind)))
    (make-node parts
               operation
               operands
               :kind kind
               :low (if is-number (kind-low kind) 0)
               :high (if is-number (kind-high kind) 0))))

(defun write-larger (writer one kind depth)
  "larger_of or largest_of on numbers of one kind."
  (let ((two (or (choose-place writer (lambda (held) (eq held kind)) (1- depth)) one)))
    (if (is-likely writer 0.4d0)
        (let ((three (write-fitting writer kind (1- depth))))
          (write-ranged (list "largest_of(" one ", " two ", " three ")")
                        'work-largest
                        (list one two three)
                        kind))
        (write-ranged (list "larger_of(" one ", " two ")") 'work-larger (list one two) kind))))

(defun choose-generic-list (writer kind depth)
  (when (is-likely writer 0.5d0)
    (choose-place writer
                  (lambda (held)
                    (and (is-list-of held kind) (<= (kind-count held) 64)))
                  (1- depth))))

(defun write-chosen (writer one kind depth)
  (let* ((test (write-truth writer (1- depth)))
         (two (or (choose-place writer (lambda (held) (is-same-kind held kind)) (1- depth)) one)))
    (write-ranged (list "chosen_of(" test ", " one ", " two ")")
                  'work-chosen
                  (list test one two)
                  kind)))

(defun write-generic (writer kind depth)
  "A call of one of the functions that take any type."
  (let ((one (choose-place writer (lambda (held) (is-same-kind held kind)) (1- depth))))
    (when one
      (if (and (is-number-kind kind) (is-likely writer 0.3d0))
          (write-larger writer one kind depth)
          (let ((listed (choose-generic-list writer kind depth)))
            (if listed
                (write-ranged (list "last_of(" listed ", " one ")")
                              'work-last
                              (list listed one)
                              kind)
                (write-chosen writer one kind depth)))))))
