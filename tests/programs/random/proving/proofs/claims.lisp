;;;; The claims themselves, the narrow names and the promises.

(in-package :proofs-claims)

(defun focus-name (hunt held)
  "Speaks about a name, so that later claims may pick it."
  (let ((node (make-node (list (scope-name-text held))
                         'work-read
                         (list (scope-name-text held))
                         :kind (scope-name-kind held)
                         :low (scope-name-low held)
                         :high (scope-name-high held)
                         :role :place)))
    (note-place hunt node held)))

(defun write-narrow-name (hunt)
  "A var of a narrow type, set from a place that is proven or not."
  (let* ((writer (hunt-writer hunt))
         (kind (pick writer (hunt-narrow hunt)))
         (name (new-name writer "narrow_"))
         (value (write-literal writer (draw-from writer (kind-low kind) (kind-high kind))))
         (line (make-node (list (format nil "var ~a: ~a = " name (kind-name kind)) value)
                          'work-declare
                          (list name value)
                          :role :line))
         (held (make-scope-name name kind :changes t)))
    (setf (node-binds line) (list name))
    (add-name writer held)
    (focus-name hunt held)

    line))

(defun write-kept (name kind parts action)
  "A claim that is a new name: its line and the kind of the name."
  (values (make-node (cons (format nil "~a: ~a = " name (kind-name kind)) parts)
                     'work-keep-result
                     (list name action)
                     :role :line)
          kind))

(defun write-type-claim (hunt name side)
  (let* ((writer (hunt-writer hunt))
         (plain (pick writer *plain-kinds*))
         (kind (pick writer (append (hunt-narrow hunt) (list plain)))))
    (write-kept name kind (list side) (list 'claim-kind side kind name))))

(defun is-cut-number (kind)
  (and (is-number-kind kind)
       (kind-base kind)))

(defun write-store-claim (hunt name side)
  "Puts the number in a place that has a narrow type already."
  (declare (ignore name))

  (let ((target (choose-place (hunt-writer hunt) #'is-cut-number 1 :changes t)))
    (when target
      (values (make-node (list target " = " side)
                         'work-store
                         (list target side (node-kind target))
                         :role :line)
              nil))))

(defun is-number-list (kind)
  (and (is-list-kind kind)
       (is-number-kind (kind-item kind))))

(defun write-index-claim (hunt name side)
  (let* ((writer (hunt-writer hunt))
         (listed (choose-place writer #'is-number-list 1))
         (kind nil))
    (if (or (not listed) (is-likely writer 0.4d0))
        (progn
          (setf listed (make-node (list "table_of_four")
                                  'work-constant
                                  (list (vector 11 22 33 44))))
          (setf kind (find-plain-kind "u8")))
        (setf kind (kind-item (node-kind listed))))

    (write-kept name kind (list listed "[" side "]") (list 'claim-item listed side name))))

(defun write-divisor-claim (hunt name side)
  (declare (ignore hunt))

  (when (>= (node-low side) 0)
    (write-kept name
                (find-plain-kind "u32")
                (list "1000 / (" side ")")
                (list 'claim-divide side name))))

(defun write-gap-claim (hunt name side)
  (let ((other (choose-number hunt)))
    (when (and other (>= (node-low side) 0) (>= (node-low other) 0))
      (let* ((is-side-first (is-likely (hunt-writer hunt) 0.5d0))
             (first-node (if is-side-first side other))
             (second-node (if is-side-first other side)))
        (write-kept name
                    (find-plain-kind "u64")
                    (list "(" first-node ") - (" second-node ")")
                    (list 'claim-difference first-node second-node name))))))

(defun write-rule-claim (hunt name side is-gap)
  "A call of gap or below, which have a rule on their two numbers, or NIL."
  (let ((other (choose-number hunt)))
    (when (and other (>= (node-low side) 0) (>= (node-low other) 0))
      (write-kept name
                  (find-plain-kind "u64")
                  (list (if is-gap "gap(" "below(") side ", " other ")")
                  (list 'claim-rule side other is-gap name)))))

(defun write-call-claim (hunt name side)
  (let ((roll (draw-roll (hunt-writer hunt))))
    (if (< roll 0.5d0)
        (write-kept name
                    (find-plain-kind "u8")
                    (list "at_near(table_of_four, " side ")")
                    (list 'claim-near side name))
        (write-rule-claim hunt name side (< roll 0.75d0)))))

(defparameter *claim-writers*
  '(write-type-claim write-type-claim write-index-claim write-index-claim write-divisor-claim
    write-gap-claim write-call-claim write-call-claim write-store-claim))

(defun write-claim (hunt)
  "A number put where the compiler has to prove something about it, or NIL."
  (let ((writer (hunt-writer hunt))
        (node (choose-number hunt)))
    (when node
      (let ((name (new-name writer "claim_"))
            (side (move-number hunt node)))
        (unless (fits-word (node-low side) (node-high side))
          (setf side node))

        (multiple-value-bind (line kind)
            (funcall (pick writer *claim-writers*) hunt name side)
          (when (and line kind)
            (setf (node-binds line) (list name))

            (let ((held (make-scope-name name kind)))
              (add-name writer held)
              (focus-name hunt held)))

          line)))))

(defun list-number-parameters (parameters)
  (remove-if-not (lambda (entry)
                   (is-number-kind (parameter-kind entry)))
                 parameters))

(defun write-promise (hunt result parameters)
  "A promise about the result, which speaks of the parameters as they are at the call, or NIL."
  (let ((writer (hunt-writer hunt)))
    (when (and (is-number-kind result) (is-likely writer 0.6d0))
      (let* ((usable (list-number-parameters parameters))
             (sign (pick writer '("==" "<=" ">=" "<" "<=")))
             (compared (if (and usable (is-likely writer 0.7d0))
                           (parameter-name (pick writer usable))
                           (pick writer *pool*))))
        (make-node (list (format nil "! result ~a ~a " sign compared))
                   'work-promise
                   (list (find-sign-work sign) compared)
                   :kind *bool-kind*)))))
