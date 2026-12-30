;;;; Picks truths: comparisons, tests of cases and lists, and their joins.

(in-package :expressions-writer)

(defun write-truth-place (writer depth)
  (choose-place writer (lambda (kind) (eq (kind-form kind) :bool)) depth))

(defun write-small-truth (writer depth)
  "A truth in sight, or at the last depth a small one. NIL asks for a larger one."
  (or (write-truth-place writer depth)
      (when (<= depth 0)
        (let ((left (write-number writer 0)))
          (if (or (not left) (node-is-literal left))
              (write-truth-literal (is-likely writer 0.5d0))
              (write-compare writer
                             left
                             (write-literal-in writer (node-low left) (node-high left))))))))

(defun write-number-test (writer depth)
  (let ((pair (write-two writer (max depth 1))))
    (if pair
        (write-compare writer (first pair) (second pair))
        (write-truth-literal (is-likely writer 0.5d0)))))

(defun is-comparable-with (kind left-kind)
  (and (may-compare kind)
       (or (and (is-list-kind kind)
                (is-list-kind left-kind)
                (is-same-kind (kind-item kind) (kind-item left-kind)))
           (is-same-kind kind left-kind))))

(defun write-equality (writer depth)
  "Two values compared as a whole, or NIL."
  (let* ((left (choose-place writer #'may-compare depth))
         (right (and left
                     (choose-place writer
                                   (lambda (kind)
                                     (is-comparable-with kind (node-kind left)))
                                   depth))))
    (when right
      (let ((is-equal (is-likely writer 0.6d0)))
        (make-node (list "(" left (if is-equal " == " " != ") right ")")
                   'work-equality
                   (list left right is-equal)
                   :kind *bool-kind*)))))

(defun is-plain-choice (kind)
  (and (eq (kind-form kind) :choice)
       (every (lambda (entry) (null (cdr entry))) (kind-cases kind))))

(defun write-case-test (writer depth)
  "Whether a choice without values is one case, or NIL."
  (let ((found (choose-place writer #'is-plain-choice depth)))
    (when found
      (let* ((case-name (car (pick writer (kind-cases (node-kind found)))))
             (is-equal (is-likely writer 0.5d0)))
        (make-node (list "(" found (if is-equal " == " " != ") case-name ")")
                   'work-case-test
                   (list found case-name is-equal)
                   :kind *bool-kind*)))))

(defun write-negation (writer depth)
  (let ((inner (write-truth writer (1- depth))))
    (make-node (list "(not " inner ")") 'work-not (list inner) :kind *bool-kind*)))

(defun write-any-all (writer depth)
  "any or all over a list, or NIL."
  (let* ((word (pick writer #("any" "all")))
         (found (choose-place writer #'is-list-kind (1- depth))))
    (when found
      (multiple-value-bind (parts test name) (write-test-argument writer word found depth)
        (make-node parts
                   'work-every
                   (list found test name (string= word "all"))
                   :kind *bool-kind*)))))

(defun write-junction (writer depth)
  (let* ((left (write-truth writer (1- depth)))
         (right (write-truth writer (1- depth)))
         (is-both (is-likely writer 0.5d0)))
    (make-node (list "(" left (if is-both " and " " or ") right ")")
               (if is-both 'work-and 'work-or)
               (list left right)
               :kind *bool-kind*)))

(defun write-truth (writer depth)
  (let ((roll (draw-roll writer)))
    (or (and (or (< roll 0.15d0) (<= depth 0)) (write-small-truth writer depth))
        (and (< roll 0.7d0) (write-number-test writer depth))
        (and (< roll 0.725d0) (> depth 0) (write-equality writer depth))
        (and (< roll 0.75d0) (write-case-test writer depth))
        (and (< roll 0.76d0) (write-negation writer depth))
        (and (< roll 0.84d0) (> depth 1) (write-any-all writer depth))
        (write-junction writer depth))))

(defun write-beside (writer node other)
  "A literal beside a typed number has to lie in that type, so one outside is replaced."
  (let ((kind (node-kind other)))
    (if (or (not (node-is-literal node))
            (not kind)
            (not (is-number-kind kind))
            (is-in-range node kind))
        node
        (write-literal writer (draw-from writer (kind-low kind) (kind-high kind))))))

(defun turn-sign (sign)
  (cond
    ((string= sign "<") ">")
    ((string= sign "<=") ">=")
    ((string= sign ">") "<")
    ((string= sign ">=") "<=")
    (t sign)))

(defun list-settled-signs (node other is-turned)
  "The signs that the type of the node leaves open beside a literal, or NIL."
  (let ((kind (node-kind node)))
    (when (and (node-is-literal other)
               kind
               (is-number-kind kind)
               (not (node-is-vague node))
               (not (node-is-literal node)))
      (let ((signs (list-open-marks (kind-low kind) (kind-high kind) (node-low other))))
        (when is-turned
          (setf signs (mapcar #'turn-sign signs)))

        (or signs (list "==" "!="))))))

(defun find-comparison (sign)
  (cond
    ((string= sign "==") '=)
    ((string= sign "!=") '/=)
    ((string= sign "<") '<)
    ((string= sign "<=") '<=)
    ((string= sign ">") '>)
    (t '>=)))

(defun write-compare (writer left right)
  (let* ((one (write-beside writer left right))
         (two (write-beside writer right left))
         (sign (pick writer (or (list-settled-signs one two nil)
                                (list-settled-signs two one t)
                                '("==" "!=" "<" "<=" ">" ">=")))))
    (make-node (write-operation one sign two)
               'work-compare
               (list (find-comparison sign) one two)
               :kind *bool-kind*)))
