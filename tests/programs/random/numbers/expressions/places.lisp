;;;; Picks places to read and write: a name, and the way from it to a field, item or part.

(in-package :expressions-writer)

(defun list-usable-names (writer changes)
  "The names in sight that are not hidden, or with changes those that may change now."
  (remove-if-not (lambda (held)
                   (and (not (scope-name-is-hidden held))
                        (or (not changes)
                            (and (scope-name-changes held)
                                 (not (scope-name-is-frozen held))))))
                 (writer-scope writer)))

;; A way from a name to a place inside it. Parts and steps stand in reverse order.
(defstruct trail
  held
  kind
  (parts '())
  (steps '())
  (holders '())
  low
  high)

(defun start-trail (held)
  (make-trail :held held
              :kind (scope-name-kind held)
              :low (scope-name-low held)
              :high (scope-name-high held)))

(defun add-trail-part (trail part)
  (push part (trail-parts trail)))

(defun is-at-wanted (writer trail wanted)
  (let ((kind (trail-kind trail)))
    (and (funcall wanted kind)
         (or (member (kind-form kind) '(:number :bool))
             (is-likely writer 0.7d0)))))

(defun enter-kind (trail kind)
  (setf (trail-kind trail) kind)

  (when (is-number-kind kind)
    (setf (trail-low trail) (kind-low kind))
    (setf (trail-high trail) (kind-high kind))))

(defun take-part (writer trail depth)
  (let ((kind (trail-kind trail)))
    (multiple-value-bind (first-end last-end)
        (write-part-ends writer (kind-count kind) (1- depth))
      (add-trail-part trail "[")
      (add-trail-part trail first-end)
      (add-trail-part trail "..")
      (add-trail-part trail last-end)
      (add-trail-part trail "]")
      (push (list :part first-end last-end) (trail-steps trail))
      (setf (trail-kind trail) (view-of (kind-item kind) (kind-count kind)))

      t)))

(defun take-field (writer trail changes)
  "Steps into a field. A field under a rule seldom changes, so the trail may end here."
  (let* ((kind (trail-kind trail))
         (fields (kind-fields kind))
         (place (draw-below (writer-source writer) (length fields)))
         (rule (and changes (kind-rule kind))))
    (unless (and rule
                 (member place (list (car rule) (cdr rule)))
                 (is-likely writer 0.9d0))
      (when rule
        (push (cons (length (trail-steps trail)) rule) (trail-holders trail)))

      (destructuring-bind (field . field-kind) (nth place fields)
        (add-trail-part trail (format nil ".~a" field))
        (push (list :field place) (trail-steps trail))
        (enter-kind trail field-kind))

      t)))

(defun take-item (writer trail depth)
  (let* ((kind (trail-kind trail))
         (index (write-index writer (kind-count kind) (1- depth))))
    (add-trail-part trail "[")
    (add-trail-part trail index)
    (add-trail-part trail "]")
    (push (list :item index) (trail-steps trail))
    (enter-kind trail (kind-item kind))

    t))

(defun take-step (writer trail depth changes)
  "Goes one step into the kind, or says with NIL that the trail ends."
  (let ((form (kind-form (trail-kind trail)))
        (prover (writer-prover writer)))
    (cond
      ((and prover (member form '(:bounded :view))) nil)
      ((and (is-list-kind (trail-kind trail))
            (is-likely writer 0.12d0)
            (> depth 0)
            (not prover))
       (take-part writer trail depth))
      ((eq form :record) (take-field writer trail changes))
      ((or (eq form :array)
           (and (member form '(:bounded :view)) (is-likely writer 0.4d0)))
       (take-item writer trail depth))
      (t nil))))

(defun finish-place (trail)
  (let ((held (trail-held trail)))
    (make-node (cons (scope-name-text held) (reverse (trail-parts trail)))
               'work-read-place
               (list held (reverse (trail-steps trail)) (reverse (trail-holders trail)))
               :kind (trail-kind trail)
               :low (trail-low trail)
               :high (trail-high trail)
               :role :place)))

(defun find-held (node)
  "The name that a place starts from, or NIL for any other node."
  (when (eq (node-operation node) 'work-read-place)
    (first (node-operands node))))

(defun follow-trail (writer trail wanted depth changes)
  (loop until (is-at-wanted writer trail wanted)
        do (unless (take-step writer trail depth changes)
             (return-from follow-trail nil)))

  (finish-place trail))

(defun pick-recent (writer names count share)
  "One of the names, and often one of the last few."
  (pick writer (if (is-likely writer share)
                   (subseq names (max 0 (- (length names) count)))
                   names)))

(defun choose-place (writer wanted depth &key changes)
  "A name, field or item whose kind passes wanted, or NIL."
  (loop repeat 8
        for usable = (list-usable-names writer changes)
        until (zerop (length usable))
        thereis (follow-trail writer
                              (start-trail (pick-recent writer usable 8 0.6d0))
                              wanted
                              depth
                              changes)))

(defun choose-number-place (writer depth)
  (choose-place writer #'is-number-kind depth))

(defun write-part-ends (writer count depth)
  "The two ends of a part, inside a list that holds count items when it is full."
  (let ((source (writer-source writer))
        (roll (draw-roll writer)))
    (cond
      ((< roll 0.5d0)
       (let* ((first-index (draw-below source count))
              (last-index (draw-from writer first-index (1- count)))
              (first-end (write-literal writer first-index)))
         (values first-end (write-literal writer last-index))))
      ((< roll 0.7d0)
       (let* ((first-index (draw-below source count))
              (first-end (write-index writer (1+ first-index) depth)))
         (values first-end (write-literal writer (draw-from writer first-index (1- count))))))
      ((< roll 0.95d0)
       (let ((first-end (write-literal writer 0)))
         (values first-end (write-index writer count depth))))
      (t
       (let ((first-end (write-index writer count depth)))
         (values first-end (write-index writer count depth)))))))

(defun is-index-name (held count)
  (and (not (scope-name-is-hidden held))
       (is-number-kind (scope-name-kind held))
       (>= (scope-name-low held) 0)
       (< (scope-name-high held) count)))

(defun write-name-read (held)
  (make-node (list (scope-name-text held))
             'work-read
             (list (scope-name-text held))
             :kind (scope-name-kind held)
             :low (scope-name-low held)
             :high (scope-name-high held)))

(defun write-near-name (writer count)
  "A name whose range lies in the list, or NIL."
  (let ((near (remove-if-not (lambda (held)
                               (is-index-name held count))
                             (writer-scope writer))))
    (when (plusp (length near))
      (write-name-read (pick writer near)))))

(defun write-computed-index (writer count depth roll)
  (let ((value (write-number writer (1- depth) (lambda (low high)
                                                  (declare (ignore high))
                                                  (>= low 0)))))
    (cond
      ((not value) (write-literal writer (draw-below (writer-source writer) count)))
      ((and (> roll 0.98d0) (not (writer-prover writer))) value)
      (t (make-node (list "(" value (format nil " % ~d)" count))
                    'work-remainder
                    (list value count)
                    :low 0
                    :high (1- count))))))

(defun write-index (writer count depth)
  (let ((roll (draw-roll writer)))
    (cond
      ((or (< roll 0.35d0) (<= depth 0))
       (write-literal writer (draw-below (writer-source writer) count)))
      ((< roll 0.55d0) (or (write-near-name writer count)
                           (write-computed-index writer count depth roll)))
      (t (write-computed-index writer count depth roll)))))
