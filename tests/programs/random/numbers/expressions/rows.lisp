;;;; Picks values that may be a when or a loop, and the rows of a when on a truth or a number.

(in-package :expressions-writer)

(defun write-whole (writer kind depth room)
  "A value that may be a when or a loop, written where a typed name is given."
  (let ((roll (draw-roll writer))
        (loops (mode-loops (writer-mode writer))))
    (cond
      ((or (<= room 0) (< roll 0.55d0)) (write-value writer kind depth))
      ((< roll 0.85d0)
       (write-choice writer
                     depth
                     (lambda ()
                       (write-ending writer kind depth (1- room)))
                     kind))
      ((and (< loops 2) (< roll 0.95d0)) (write-reduce writer kind depth room))
      ((and (< roll 0.97d0) (member (kind-form kind) '(:number :bool)))
       (write-reduce-call writer kind depth))
      ((and (eq (kind-form kind) :array) (< loops 2)) (write-collect writer kind depth room))
      (t (write-value writer kind depth)))))

(defun write-ending (writer kind depth room)
  "A value for a row: one expression, or a block that ends in one."
  (if (or (<= room 0) (is-likely writer 0.6d0))
      (write-value writer kind (1- depth))
      (let* ((mark (mark-scope writer))
             (lines (write-statements writer (draw-from writer 1 2) (1- room) (1- depth)))
             (last-node (write-whole writer kind (1- depth) (1- room))))
        (forget-names writer mark)

        (write-block lines last-node kind))))

(defun write-block (lines last-node &optional kind)
  (make-node (append (list (format nil "{~%"))
                     lines
                     (when last-node
                       (list last-node (format nil "~%")))
                     (list "}"))
             'work-block
             (list lines last-node)
             :kind kind))

;; A row is a list of its text, which may be parts, its pattern and its body.
(defun list-row-parts (row)
  (destructuring-bind (text pattern body) row
    (declare (ignore pattern))

    (append (if (listp text) text (list text))
            (list " -> " body (format nil "~%")))))

(defun write-rows (subject rows kind)
  (make-node (append (list "when " subject (format nil " {~%"))
                     (loop for row in rows
                           append (list-row-parts row))
                     (list "}"))
             'work-rows
             (list subject rows)
             :kind kind))

(defun write-cuts (writer low high)
  "Ranges that cover low to high once, each its first and last number."
  (let ((points (list low)))
    (loop repeat (draw-from writer 1 4)
          do (pushnew (node-low (write-literal-in writer low high)) points))

    (loop for (start next) on (sort points #'<)
          collect (cons start (if next (1- next) high)))))

(defun print-range (start end)
  (if (= start end)
      (format nil "~d" start)
      (format nil "~d..~d" start end)))

(defun write-truth-rows (writer depth body kind)
  (let* ((subject (write-truth writer depth))
         (when-true (funcall body))
         (when-false (funcall body)))
    (write-rows subject
                (list (list "true" (list 'match-truth t) when-true)
                      (list "false" (list 'match-truth nil) when-false))
                kind)))

(defun write-choice (writer depth body kind)
  "A when whose rows the body writes."
  (let ((roll (draw-roll writer)))
    (cond
      ((< roll 0.35d0) (write-truth-rows writer depth body kind))
      ((< roll 0.65d0) (write-number-rows writer depth body kind))
      (t (or (and (< roll 0.8d0) (write-case-rows writer depth body kind))
             (write-other-rows writer depth body kind roll))))))

(defun write-other-rows (writer depth body kind roll)
  (cond
    ((< roll 0.85d0) (write-pair-rows writer depth body kind))
    ((< roll 0.9d0) (or (write-list-rows writer depth body kind)
                        (write-guard-rows writer depth body kind)))
    ((< roll 0.96d0) (write-any-rows writer depth body kind))
    ((< roll 0.98d0) (write-held-rows writer depth body kind))
    (t (write-guard-rows writer depth body kind))))

(defun write-equality-rows (subject held body kind)
  (let* ((is-held (funcall body))
         (is-other (funcall body)))
    (write-rows subject
                (list (list (format nil "^~a" (first (node-parts held)))
                            (list 'match-equal held)
                            is-held)
                      (list "_" (list 'match-unequal held) is-other))
                kind)))

(defun write-held-rows (writer depth body kind)
  "A row for the value that another name holds."
  (let ((held (choose-number-place writer 0)))
    (if (or (not held) (/= (length (node-parts held)) 1) (not (node-kind held)))
        (write-guard-rows writer depth body kind)
        (let* ((held-kind (node-kind held))
               (subject (or (choose-place writer (lambda (other) (eq other held-kind)) depth)
                            (write-fitting writer held-kind depth))))
          (if (or (node-is-literal subject) (not (eq (node-kind subject) held-kind)))
              (write-guard-rows writer depth body kind)
              (write-equality-rows subject held body kind))))))

(defun is-open-subject (subject)
  (and subject
       (not (node-is-literal subject))
       (not (node-is-vague subject))
       (< (node-low subject) (node-high subject))))

(defun write-number-subject (writer depth)
  "A number with more than one value, for the rows of a when."
  (loop repeat 4
        for subject = (if (is-likely writer 0.6d0)
                          (choose-number-place writer depth)
                          (write-number writer depth))
        do (when (is-open-subject subject)
             (return-from write-number-subject subject)))

  (let ((kind (pick-number-kind writer)))
    (write-annotated (write-fitting writer kind 0) kind)))

(defun write-while-narrow (subject start end body)
  "Writes a row body in which the subject is known to lie from start to end."
  (let ((held (find-held subject)))
    (if (or (not held) (/= (length (node-parts subject)) 1) (scope-name-changes held))
        (funcall body)
        (let ((low (scope-name-low held))
              (high (scope-name-high held)))
          (setf (scope-name-low held) (max low start))
          (setf (scope-name-high held) (min high end))

          (prog1 (funcall body)
            (setf (scope-name-low held) low)
            (setf (scope-name-high held) high))))))

(defun write-range-row (subject range body)
  (destructuring-bind (start . end) range
    (let ((made (write-while-narrow subject start end body)))
      (list (print-range start end) (list 'match-range start end) made))))

(defun write-outside-row (writer subject ranges body)
  "The row for the numbers that no other range takes, which may name them."
  (if (and (is-likely writer 0.5d0) (node-kind subject))
      (let ((name (new-name writer "rest_"))
            (mark (mark-scope writer)))
        (add-name writer (make-scope-name name
                                          (node-kind subject)
                                          :low (node-low subject)
                                          :high (node-high subject)))

        (let ((made (funcall body)))
          (forget-names writer mark)

          (list name (list 'match-outside ranges name) made)))
      (list "_" (list 'match-outside ranges nil) (funcall body))))

(defun write-number-rows (writer depth body kind)
  (let* ((subject (write-number-subject writer depth))
         (ranges (write-cuts writer (node-low subject) (node-high subject)))
         (outside (when (is-likely writer 0.6d0)
                    (draw-below (writer-source writer) (length ranges))))
         (rows (loop for range in ranges
                     for place from 0
                     unless (eql place outside)
                       collect (write-range-row subject range body))))
    (when outside
      (let* ((others (loop for range in ranges
                           for place from 0
                           unless (eql place outside)
                             collect range))
             (last-row (write-outside-row writer subject others body)))
        (setf rows (append rows (list last-row)))))

    (write-rows subject (shuffle (writer-source writer) rows) kind)))

(defun write-guarded-rows (writer subject name depth body kind)
  (let* ((mark (mark-scope writer))
         (held (add-name writer (make-scope-name name
                                                 (node-kind subject)
                                                 :low (node-low subject)
                                                 :high (node-high subject))))
         (limit-at (or (write-number writer (1- depth)) (write-literal writer 3)))
         (guard (write-compare writer
                               (make-node (list name) 'work-read (list name)
                                          :kind (scope-name-kind held))
                               limit-at))
         (guarded (funcall body))
         (memo (list nil)))
    (forget-names writer mark)

    (write-rows subject
                (list (list (list name " if " guard)
                            (list 'match-guard name guard memo)
                            guarded)
                      (list "_" (list 'match-unguarded memo) (funcall body)))
                kind)))

(defun write-guard-rows (writer depth body kind)
  (let ((subject (write-number-subject writer depth)))
    (if (not (node-kind subject))
        (write-number-rows writer depth body kind)
        (write-guarded-rows writer subject (new-name writer "given_") depth body kind))))
