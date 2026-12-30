;;;; Picks numbers from conversions, calls and lists, and fits a number to a kind.

(in-package :expressions-writer)

(defun write-converted (writer depth)
  (let* ((kind (pick-number-kind writer))
         (value (write-number writer (1- depth))))
    (when (and value (not (node-is-literal value)))
      (write-convert writer value kind))))

(defun write-as (value kind operation)
  (make-node (list "(" value (format nil " as ~a)" (kind-name kind)))
             operation
             (list value kind)
             :kind kind
             :low (kind-low kind)
             :high (kind-high kind)))

(defun write-called (word value kind operation)
  (make-node (list (format nil "~a(" word) value (format nil ", ~a)" (kind-name kind)))
             operation
             (list value kind)
             :kind kind
             :low (kind-low kind)
             :high (kind-high kind)))

(defun may-check-range (writer value kind roll)
  "A conversion by as, which faults when the value is out of range."
  (let ((fits (<= (kind-low kind) (node-low value) (node-high value) (kind-high kind)))
        (never (or (< (node-high value) (kind-low kind))
                   (< (kind-high kind) (node-low value)))))
    (or (and fits (< roll 0.3d0))
        (and (< roll 0.02d0)
             (not never)
             (not (mode-in-secret (writer-mode writer)))
             (not (writer-prover writer))))))

(defun may-take-bits (value kind roll)
  (let ((source-kind (node-kind value)))
    (and (> roll 0.8d0)
         source-kind
         (not (node-is-vague value))
         (= (kind-bits source-kind) (kind-bits kind))
         (not (eq source-kind kind))
         (not (kind-base kind)))))

(defun write-convert (writer value kind)
  (let ((roll (draw-roll writer)))
    (cond
      ((may-check-range writer value kind roll) (write-as value kind 'work-check-range))
      ((may-take-bits value kind roll) (write-called "bits" value kind 'work-cut))
      ((and (kind-base kind) (> roll 0.6d0)) (write-called "wrap" value kind 'work-wrap))
      ((or (< roll 0.55d0) (kind-base kind)) (write-called "clamp" value kind 'work-clamp))
      (t (write-called "wrap" value kind 'work-cut)))))

(defun is-pure (held)
  (and (routine-result held)
       (not (routine-prints held))
       (every (lambda (entry)
                (member (parameter-mode entry) '("" "copy") :test #'string=))
              (routine-parameters held))))

(defun list-callable (writer good)
  "The functions without print and change that give a result which passes good."
  (remove-if-not (lambda (held)
                   (and (is-pure held)
                        (funcall good (routine-result held))))
                 (declared-functions (writer-declared writer))))

(defun write-called-number (writer depth)
  (let ((usable (list-callable writer #'is-number-kind)))
    (when (and (has-items usable) (>= depth 2))
      (write-call writer (pick writer usable) depth))))

(defun list-parts (start nodes end)
  "The start, the nodes with commas between them, and the end."
  (append (list start)
          (loop for node in nodes
                for index from 0
                when (plusp index)
                  collect ", "
                collect node)
          (list end)))

(defun write-call (writer held depth)
  (let* ((inner (loop for entry in (routine-parameters held)
                      collect (write-value writer (parameter-kind entry) (1- depth))))
         (result (routine-result held))
         (is-number (is-number-kind result)))
    (make-node (list-parts (format nil "~a(" (routine-name held)) inner ")")
               'work-call
               (list held inner)
               :kind result
               :low (if is-number (kind-low result) 0)
               :high (if is-number (kind-high result) 0))))

(defun write-ends (writer depth)
  (let* ((count (pick writer '(2 2 3)))
         (kind (pick-number-kind writer))
         (items (loop repeat count
                      collect (write-value writer kind (1- depth)))))
    (unless (every #'node-is-literal items)
      (let* ((is-largest (is-likely writer 0.5d0))
             (picker (if is-largest 'max 'min)))
        (make-node (list-parts (if is-largest "max([" "min([") items "])")
                   'work-extreme
                   (list picker items)
                   :kind kind
                   :low (reduce picker (mapcar #'node-low items))
                   :high (reduce picker (mapcar #'node-high items))
                   :is-vague t)))))

(defun write-length (writer found)
  (make-node (list "length(" found ")")
             'work-length
             (list found)
             :kind (writer-usize writer)
             :low 0
             :high (kind-count (node-kind found))))

(defun write-sum (found)
  (let* ((kind (node-kind found))
         (most (kind-count kind))
         (low (min 0 (* (kind-low (kind-item kind)) most)))
         (high (max 0 (* (kind-high (kind-item kind)) most))))
    (when (fits-word low high)
      (make-node (list "sum(" found ")") 'work-sum (list found) :low low :high high))))

(defun write-list-extreme (writer found)
  (when (eq (kind-form (node-kind found)) :array)
    (let* ((word (pick writer #("min" "max")))
           (item (kind-item (node-kind found))))
      (make-node (list (format nil "~a(" word) found ")")
                 'work-list-extreme
                 (list (if (string= word "min") 'min 'max) found)
                 :kind item
                 :low (kind-low item)
                 :high (kind-high item)))))

(defun write-count (writer found depth)
  (let ((most (kind-count (node-kind found))))
    (multiple-value-bind (test name)
        (write-function-argument writer
                                 (kind-item (node-kind found))
                                 *bool-kind*
                                 (1- depth))
      (make-node (list "count(" found (format nil ", (~a) -> " name) test ")")
                 'work-count
                 (list found test name)
                 :kind (writer-usize writer)
                 :low 0
                 :high most))))

(defun write-folded (writer depth)
  "sum, count, length, min and max over a list."
  (let* ((word (pick writer #("sum" "count" "length" "ends")))
         (is-counting (member word '("count" "length") :test #'string=))
         (found (choose-place writer
                              (lambda (kind)
                                (and (is-list-kind kind)
                                     (or is-counting (is-number-kind (kind-item kind)))))
                              (1- depth))))
    (when found
      (cond
        ((string= word "length") (write-length writer found))
        ((string= word "sum") (write-sum found))
        ((string= word "ends") (write-list-extreme writer found))
        (t (write-count writer found depth))))))

(defun write-function-argument (writer item result depth &key low high)
  "The body of a function of one item, and the name of the item."
  (let ((name (new-name writer "each_"))
        (mark (mark-scope writer)))
    (add-name writer (make-scope-name name item :low low :high high))

    (let ((node (write-value writer result (max depth 1))))
      (forget-names writer mark)

      (values node name))))

(defun is-in-range (node kind)
  (<= (kind-low kind) (node-low node) (node-high node) (kind-high kind)))

(defun write-fitting (writer kind depth &optional (good (constantly t)))
  "A number that goes where the kind stands."
  (loop repeat 4
        for made = (write-one-number writer depth)
        do (when (and made (funcall good made))
             (cond
               ((is-in-range made kind) (return-from write-fitting made))
               ((not (node-is-literal made))
                (return-from write-fitting (write-convert writer made kind))))))

  (let ((found (choose-place writer (lambda (held) (eq held kind)) 0)))
    (if (and found (is-likely writer 0.7d0))
        found
        (write-literal-in writer (kind-low kind) (kind-high kind)))))
