;;;; Changes a number behind a guard, in one of the ways that a proof could miss.

(in-package :proofs-claims)

(defun add-word-helper (hunt kind word)
  "A small function on one number type, written when it is first used. Gives its name."
  (let ((name (format nil "~a_~a" word (string-downcase (kind-name kind)))))
    (add-helper hunt name (print-helper word name (kind-name kind)))

    name))

(defun is-plain-number (kind)
  (and (is-number-kind kind)
       (not (kind-base kind))))

(defun choose-spoken-place (hunt)
  "A place of a name that one of the last numbers reads, or NIL."
  (let* ((writer (hunt-writer hunt))
         (names (loop for spoken across (last-items (hunt-focus hunt) 3)
                      append (spoken-uses spoken)))
         (near (remove-if-not (lambda (held)
                                (and (member (scope-name-text held) names :test #'string=)
                                     (scope-name-changes held)
                                     (not (scope-name-is-frozen held))
                                     (not (scope-name-is-hidden held))))
                              (writer-scope writer))))
    (when (plusp (length near))
      (let* ((chosen (pick writer near))
             (others (remove-if (lambda (held)
                                  (or (eq held chosen) (scope-name-is-hidden held)))
                                (writer-scope writer))))
        (map nil (lambda (held) (setf (scope-name-is-hidden held) t)) others)

        (let ((found (choose-place writer #'is-plain-number 1 :changes t)))
          (map nil (lambda (held) (setf (scope-name-is-hidden held) nil)) others)

          found)))))

(defun choose-plain-place (hunt changes)
  "A place that is a number of a plain type, best one that a guard spoke about."
  (let ((writer (hunt-writer hunt)))
    (or (and changes
             (plusp (length (hunt-focus hunt)))
             (is-likely writer 0.7d0)
             (choose-spoken-place hunt))
        (choose-place writer #'is-plain-number 1 :changes changes))))

(defun set-place-hidden (node is-hidden)
  (setf (scope-name-is-hidden (find-held node)) is-hidden))

(defun write-set-line (hunt target)
  (let ((value (write-fitting (hunt-writer hunt) (node-kind target) 1)))
    (make-node (list target " = " value) 'work-assign (list target value) :role :line)))

(defun write-swap-line (hunt target name)
  (set-place-hidden target t)

  (let ((other (choose-plain-place hunt t)))
    (set-place-hidden target nil)

    (when (and other (eq (node-kind other) (node-kind target)))
      (make-node (list (format nil "~a(" name) target ", " other ")")
                 'work-exchange
                 (list target other)
                 :role :line))))

(defun write-add-line (hunt target name)
  (set-place-hidden target t)

  (let* ((kind (node-kind target))
         (amount (write-fitting (hunt-writer hunt) kind 1)))
    (set-place-hidden target nil)

    (make-node (list (format nil "~a(" name) target ", " amount ")")
               'work-add-to
               (list target amount kind)
               :role :line)))

(defun write-function-line (hunt target name word)
  "A call of a helper with a written function."
  (set-place-hidden target t)

  (let ((kind (node-kind target)))
    (multiple-value-bind (body given) (write-function-argument (hunt-writer hunt) kind kind 1)
      (set-place-hidden target nil)

      (make-node (list (format nil "~a(" name) target (format nil ", (~a) -> " given) body ")")
                 'work-apply-times
                 (list target body given (if (string= word "each") 3 1))
                 :role :line))))

(defun write-changing-line (hunt word)
  (let ((target (choose-plain-place hunt t)))
    (when target
      (if (string= word "set")
          (write-set-line hunt target)
          (let ((name (add-word-helper hunt (node-kind target) word)))
            (cond
              ((string= word "two") (write-swap-line hunt target name))
              ((string= word "add") (write-add-line hunt target name))
              (t (write-function-line hunt target name word))))))))

(defun choose-source (hunt)
  "A number of a plain type to read, or NIL."
  (let ((source (choose-number hunt)))
    (if (or (not source) (not (node-kind source)) (kind-base (node-kind source)))
        (choose-plain-place hunt nil)
        source)))

(defun write-made-line (hunt made kind parts action)
  "A line that gives a new name what a helper gives, and speaks about it."
  (let ((line (make-node (cons (format nil "~a = " made) parts)
                         (first action)
                         (rest action)
                         :role :line))
        (held (make-scope-name made kind)))
    (setf (node-binds line) (list made))
    (add-name (hunt-writer hunt) held)
    (focus-name hunt held)

    line))

(defun write-called-when (hunt source name made)
  "A helper that calls the function only below 3."
  (let ((kind (node-kind source)))
    (when (>= (kind-high kind) 200)
      (multiple-value-bind (body given) (write-function-argument (hunt-writer hunt) kind kind 1)
        (write-made-line
         hunt
         made
         kind
         (list (format nil "~a(" name) source (format nil ", (~a) -> " given) body ")")
         (list 'work-keep-result made (list 'act-when source body given)))))))

(defun write-called-pair (hunt source name made word)
  (let* ((writer (hunt-writer hunt))
         (kind (node-kind source))
         (other (if (is-likely writer 0.5d0)
                    (write-fitting writer kind 1)
                    (write-literal writer (pick writer *pool*))))
         (action (if (string= word "less")
                     (list 'act-less source other)
                     (list 'act-sum source other kind))))
    (write-made-line hunt
                     made
                     kind
                     (list (format nil "~a(" name) source ", " other ")")
                     (list 'work-keep-result made action))))

(defun write-made-by (hunt word)
  "A name whose value comes from a helper, with or without a promise."
  (let ((source (choose-source hunt)))
    (when source
      (let* ((kind (node-kind source))
             (name (add-word-helper hunt kind word))
             (made (new-name (hunt-writer hunt) "made_")))
        (cond
          ((string= word "when") (write-called-when hunt source name made))
          ((string= word "same")
           (write-made-line hunt
                            made
                            kind
                            (list (format nil "~a(" name) source ")")
                            (list 'work-declare made source)))
          (t (write-called-pair hunt source name made word)))))))

(defun write-change (hunt)
  (let ((word (pick (hunt-writer hunt)
                    '("add" "act" "each" "two" "own" "when" "same" "less" "set"))))
    (if (member word '("own" "when" "same" "less") :test #'string=)
        (write-made-by hunt word)
        (write-changing-line hunt word))))
