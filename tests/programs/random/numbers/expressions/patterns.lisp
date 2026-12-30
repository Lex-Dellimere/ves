;;;; Picks the rows of a when on a list, on cases of a choice, on two subjects or on any values.

(in-package :expressions-writer)

;; A pattern to write is a list of its text, the pattern of the model and the names it binds.
(defun write-binding-pattern (writer kind low high)
  (let ((name (new-name writer "bound_")))
    (list (list name
                (list 'match-binding name)
                (list (make-scope-name name kind :low low :high high))))))

(defun write-range-patterns (writer kind low high)
  (loop for (start . end) in (write-cuts writer
                                         (or low (kind-low kind))
                                         (or high (kind-high kind)))
        collect (list (print-range start end) (list 'match-range start end) '())))

(defun write-held-patterns (writer case-name held room)
  (loop for (text pattern names) in (write-patterns writer held (1- room))
        collect (list (format nil "~a(~a)" case-name text)
                      (list 'match-case case-name pattern)
                      names)))

(defun write-case-patterns (writer kind room)
  (loop for (case-name . held) in (kind-cases kind)
        append (if held
                   (write-held-patterns writer case-name held room)
                   (list (list case-name (list 'match-case case-name nil) '())))))

(defun write-patterns (writer kind room &key low high)
  "Patterns that cover every value of a kind once."
  (cond
    ((or (is-likely writer 0.15d0) (<= room 0))
     (list (list "_" (list 'match-anything) '())))
    ((or (is-likely writer 0.15d0)
         (not (member (kind-form kind) '(:number :bool :choice :tuple))))
     (write-binding-pattern writer kind low high))
    ((is-number-kind kind) (write-range-patterns writer kind low high))
    ((eq (kind-form kind) :bool)
     (list (list "true" (list 'match-truth t) '())
           (list "false" (list 'match-truth nil) '())))
    ((eq (kind-form kind) :choice) (write-case-patterns writer kind room))
    (t (write-tuple-patterns writer (kind-items kind) (1- room)))))

(defun spread-patterns (writer items room)
  "Every way to take one pattern of each item, as texts, patterns and names."
  (if (not items)
      (list (list '() '() '()))
      (loop for (text pattern names) in (write-patterns writer (first items) room)
            append (loop for (texts patterns more) in (spread-patterns writer (rest items) room)
                         collect (list (cons text texts)
                                       (cons pattern patterns)
                                       (append names more))))))

(defun write-tuple-patterns (writer items room)
  (loop for (texts patterns names) in (spread-patterns writer items room)
        collect (list (format nil "(~{~a~^, ~})" texts) (list 'match-tuple patterns) names)))

(defun choose-subject (writer depth)
  (choose-place writer
                (lambda (held)
                  (or (member (kind-form held) '(:choice :bool :tuple))
                      (and (is-number-kind held) (is-likely writer 0.3d0))))
                depth))

(defun choose-subject-patterns (writer subjects)
  "At most fourteen rows for the subjects, or NIL."
  (loop repeat 6
        for patterns = (if (rest subjects)
                           (write-tuple-patterns writer (mapcar #'node-kind subjects) 1)
                           (write-patterns writer (node-kind (first subjects)) 2))
        when (<= (length patterns) 14)
          return patterns))

(defun write-named-row (writer text pattern names body)
  (let ((mark (mark-scope writer)))
    (dolist (held names)
      (add-name writer held))

    (let ((made (funcall body)))
      (forget-names writer mark)

      (list text pattern made))))

(defun write-subject (subjects)
  (if (rest subjects)
      (make-node (list-parts "(" subjects ")") 'work-list (list subjects))
      (first subjects)))

(defun write-any-rows (writer depth body kind)
  (let* ((found (loop repeat (pick writer '(1 2 2 3))
                      collect (choose-subject writer depth)))
         (subjects (remove nil found))
         (patterns (and subjects (choose-subject-patterns writer subjects))))
    (if (not patterns)
        (write-guard-rows writer depth body kind)
        (let* ((subject (write-subject subjects))
               (rows (loop for (text pattern names) in patterns
                           collect (write-named-row writer text pattern names body))))
          (write-rows subject (shuffle (writer-source writer) rows) kind)))))

(defun write-rest-name (writer listed size)
  "The name for the items behind or before those of the row, with its kind."
  (let ((name (new-name writer "rest_"))
        (left (- (kind-count listed) size)))
    (make-scope-name name
                     (if (eq (kind-form listed) :array)
                         (array-of (kind-item listed) left)
                         (view-of (kind-item listed) left)))))

(defun list-end-texts (texts rest-name is-at-end)
  (let ((rest-text (format nil "..~a" (or rest-name ""))))
    (if is-at-end
        (cons rest-text texts)
        (append texts (list rest-text)))))

(defun write-size-row (writer found size is-last body)
  "The row for a list of so many items, or with is-last of at least so many."
  (let* ((listed (node-kind found))
         (names (loop repeat size
                      collect (make-scope-name (new-name writer "first_") (kind-item listed))))
         (texts (mapcar #'scope-name-text names))
         (rest-name nil)
         (is-at-end nil))
    (when is-last
      (when (is-likely writer 0.5d0)
        (let ((held (write-rest-name writer listed size)))
          (setf rest-name (scope-name-text held))
          (setf names (append names (list held)))))

      (setf is-at-end (and (is-likely writer 0.3d0) (> size 0)))
      (setf texts (list-end-texts texts rest-name is-at-end)))

    (write-frozen-row writer
                      found
                      (format nil "[~{~a~^, ~}]" texts)
                      (list 'match-list size is-last rest-name
                            (mapcar #'scope-name-text (subseq names 0 size)) is-at-end)
                      names
                      body)))

(defun write-frozen-row (writer found text pattern names body)
  "A row whose body may not change the list that the when reads."
  (let* ((held (find-held found))
         (was-frozen (scope-name-is-frozen held))
         (mark (mark-scope writer)))
    (dolist (name names)
      (add-name writer name))

    (setf (scope-name-is-frozen held) t)

    (let ((made (funcall body)))
      (setf (scope-name-is-frozen held) was-frozen)
      (forget-names writer mark)

      (list text pattern made))))

(defun write-list-rows (writer depth body kind)
  "Rows by how many items a list holds, or NIL."
  (let ((found (choose-place writer
                             (lambda (held)
                               (and (is-list-kind held) (> (kind-count held) 1)))
                             depth)))
    (when found
      (let* ((listed (node-kind found))
             (most (draw-from writer 1 (min 3 (1- (kind-count listed)))))
             (least (if (eq (kind-form listed) :array) most 0))
             (rows (loop for size from least to most
                         collect (write-size-row writer found size (= size most) body))))
        (write-rows found rows kind)))))

(defun find-chosen-subject (writer depth)
  "A choice in sight, or one of a kind that is picked first."
  (or (choose-place writer (lambda (held) (eq (kind-form held) :choice)) depth)
      (let ((choices (declared-choices (writer-declared writer))))
        (when (has-items choices)
          (let ((chosen (pick writer choices)))
            (choose-place writer (lambda (held) (eq held chosen)) depth))))))

(defun write-held-row (writer case-name held body)
  (let ((bound (new-name writer "inner_")))
    (if (is-likely writer 0.2d0)
        (list (format nil "~a(_)" case-name) (list 'match-case case-name nil) (funcall body))
        (let ((mark (mark-scope writer)))
          (add-name writer (make-scope-name bound held))

          (let ((made (funcall body)))
            (forget-names writer mark)

            (list (format nil "~a(~a)" case-name bound)
                  (list 'match-case-bound case-name bound)
                  made))))))

(defun write-case-row (writer entry body)
  (destructuring-bind (case-name . held) entry
    (if held
        (write-held-row writer case-name held body)
        (list case-name (list 'match-case case-name nil) (funcall body)))))

(defun split-cases (writer cases)
  "Now and then only some of the cases get rows of their own."
  (if (and (> (length cases) 2) (is-likely writer 0.4d0))
      (let* ((mixed (shuffle (writer-source writer) cases))
             (size (draw-from writer 1 (1- (length mixed)))))
        (values (subseq mixed 0 size) (subseq mixed size)))
      (values cases '())))

(defun write-case-rows (writer depth body kind)
  "Rows for the cases of a choice, or NIL."
  (let ((found (find-chosen-subject writer depth)))
    (when found
      (multiple-value-bind (cases others) (split-cases writer (kind-cases (node-kind found)))
        (let ((rows (loop for entry in cases
                          collect (write-case-row writer entry body))))
          (when others
            (let ((last-row (list "_" (list 'match-cases (mapcar #'car others)) (funcall body))))
              (setf rows (append rows (list last-row)))))

          (write-rows found rows kind))))))

(defun write-second-patterns (writer second-node)
  "Patterns for the second subject, as texts and patterns of the model."
  (cond
    ((is-likely writer 0.3d0) (list (list "_" (list 'match-anything))))
    ((eq (node-kind second-node) *bool-kind*)
     (list (list "true" (list 'match-truth t))
           (list "false" (list 'match-truth nil))))
    (t (loop for (start . end) in (write-cuts writer
                                              (node-low second-node)
                                              (node-high second-node))
             collect (list (print-range start end) (list 'match-range start end))))))

(defun list-first-ranges (writer first-node)
  (let ((ranges (write-cuts writer (node-low first-node) (node-high first-node))))
    (subseq ranges 0 (min 3 (length ranges)))))

(defun write-pair-row (entry body)
  (destructuring-bind (range text pattern) entry
    (destructuring-bind (start . end) range
      (list (format nil "(~a, ~a)" (print-range start end) text)
            (list 'match-pair start end pattern)
            (funcall body)))))

(defun write-pair-rows (writer depth body kind)
  "Ranges of a first subject, and for each of them ranges of a second one."
  (let* ((first-node (write-number-subject writer depth))
         (second-node (if (is-likely writer 0.4d0)
                          (write-truth writer depth)
                          (write-number-subject writer depth)))
         (subject (make-node (list "(" first-node ", " second-node ")")
                             'work-list
                             (list (list first-node second-node))))
         (entries (loop for range in (list-first-ranges writer first-node)
                        append (loop for (text pattern) in (write-second-patterns writer
                                                                                  second-node)
                                     collect (list range text pattern))))
         (end (cdr (first (first (last entries)))))
         (rows (loop for entry in entries
                     collect (write-pair-row entry body))))
    (when (< end (node-high first-node))
      (let ((text (format nil "(~a, _)" (print-range (1+ end) (node-high first-node))))
            (made (funcall body)))
        (setf rows (append rows (list (list text (list 'match-above end) made))))))

    (write-rows subject rows kind)))
