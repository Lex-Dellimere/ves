;;;; Guards in front of claims: a when, rows of ranges, a length and an early return.

(in-package :proofs-claims)

(defun write-nothing ()
  (make-node (list "none") 'work-nothing '()))

(defun write-nothing-line ()
  (make-node (list (format nil "none~%")) 'work-nothing '()))

(defun write-truth-when (test when-true when-false)
  (write-rows test
              (list (list "true" (list 'match-truth t) when-true)
                    (list "false" (list 'match-truth nil) when-false))
              nil))

(defun end-lines (lines)
  "The lines that are there, each with its end."
  (loop for line in lines
        when line
          collect (end-line line)))

(defun write-guarded-block (hunt room depth &optional (most 2))
  "A block of statements that ends with claims about what the guard said."
  (let* ((writer (hunt-writer hunt))
         (mark (mark-scope writer))
         (spoken (length (hunt-focus hunt)))
         (lines (write-statements writer (draw-from writer 0 2) (1- room) (1- depth))))
    (when (is-likely writer 0.4d0)
      (let ((made (write-lending-call hunt depth)))
        (when made
          (setf lines (append lines (end-lines (list made)))))))

    (dotimes (turn (draw-from writer 1 most))
      (let ((made (write-claim hunt)))
        (when made
          (setf lines (append lines (end-lines (list made)))))))

    (forget-names writer mark)
    (setf (fill-pointer (hunt-focus hunt)) spoken)

    (if lines
        (write-block (append lines (list (write-nothing-line))) nil)
        (write-nothing))))

(defun write-range-row (start end body)
  (list (print-range start end) (list 'match-range start end) body))

(defun list-row-points (writer node)
  (let ((low (node-low node))
        (high (node-high node)))
    (let ((points (list low)))
      (loop repeat (pick writer '(1 2 3 12))
            do (let* ((drawn (pick writer *pool*))
                      (near (+ drawn (draw-from writer -1 1))))
                 (pushnew (min (max near low) high) points)))

      (sort points #'<))))

(defun write-guard-rows (hunt node room depth)
  "A when with rows of ranges, few or many, of which one may be the last row."
  (let* ((writer (hunt-writer hunt))
         (points (list-row-points writer node))
         (outside (draw-from writer 0 (1- (length points))))
         (ranges (loop for (start next) on points
                       collect (cons start (if next (1- next) (node-high node)))))
         (rows (loop for (start . end) in ranges
                     for place from 0
                     collect (let ((body (if (or (< (length points) 5) (is-likely writer 0.3d0))
                                             (write-guarded-block hunt room depth 1)
                                             (write-nothing))))
                               (if (= place outside)
                                   (let ((others (remove (nth place ranges) ranges)))
                                     (list "_" (list 'match-outside others nil) body))
                                   (write-range-row start end body))))))
    (write-rows node (shuffle (writer-source writer) rows) nil)))

(defun write-guard (hunt room depth)
  (let* ((writer (hunt-writer hunt))
         (node (choose-number hunt :depth depth :is-signed (is-likely writer 0.4d0))))
    (when node
      (note-place hunt node)

      (if (is-likely writer 0.3d0)
          (write-guard-rows hunt node room depth)
          (let* ((holds (write-test hunt node))
                 (first-block (write-guarded-block hunt room depth))
                 (second-block (if (is-likely writer 0.4d0)
                                   (write-guarded-block hunt room depth)
                                   (write-nothing))))
            (write-truth-when holds first-block second-block))))))

(defun write-list-change (hunt listed)
  "Makes the list shorter or longer, or gives it a new value."
  (let* ((writer (hunt-writer hunt))
         (kind (node-kind listed))
         (way (pick writer '("clear" "shorten" "append" "whole"))))
    (cond
      ((string= way "clear")
       (make-node (list "Bounded::clear(" listed ")") 'work-clear (list listed) :role :line))
      ((string= way "shorten")
       (let ((count (draw-from writer 0 3)))
         (make-node (list "Bounded::shorten(" listed (format nil ", ~d)" count))
                    'work-shorten
                    (list listed count)
                    :role :line)))
      ((string= way "append")
       (let ((value (write-value writer (kind-item kind) 0)))
         (make-node (list "Bounded::append(" listed ", " value ")")
                    'work-push
                    (list listed value (kind-count kind))
                    :role :line)))
      (t (let ((value (write-value writer kind 1)))
           (make-node (list listed " = " value)
                      'work-assign
                      (list listed value)
                      :role :line))))))

(defun choose-index (hunt listed size)
  "Where an item is read: the parts of the text and what the model takes for them."
  (let* ((writer (hunt-writer hunt))
         (roll (draw-roll writer)))
    (cond
      ((< roll 0.6d0)
       (let ((place (max 0 (- size (pick writer '(0 1 1 2))))))
         (values (list (format nil "~d" place)) place)))
      ((< roll 0.8d0) (values (list "length(" listed ") - 1") :last))
      (t (let ((number (or (choose-number hunt) (write-literal writer 0))))
           (values (list number) number))))))

(defun write-item-read (hunt listed size)
  (let* ((writer (hunt-writer hunt))
         (name (new-name writer "claim_"))
         (kind (kind-item (node-kind listed))))
    (multiple-value-bind (parts place) (choose-index hunt listed size)
      (let ((line (make-node (append (list (format nil "~a: ~a = " name (kind-name kind))
                                           listed
                                           "[")
                                     parts
                                     (list "]"))
                             'work-read-item
                             (list name listed place)
                             :role :line)))
        (setf (node-binds line) (list name))
        (add-name writer (make-scope-name name kind))

        line))))

(defun is-queried-list (kind)
  (member (kind-form kind) '(:bounded :view)))

(defun choose-queried-list (writer)
  "A list whose length may differ, often one that may change."
  (or (choose-place writer #'is-queried-list 1 :changes (is-likely writer 0.7d0))
      (choose-place writer #'is-queried-list 1)))

(defun may-change-list (listed)
  (let ((held (find-held listed)))
    (and (scope-name-changes held)
         (not (scope-name-is-frozen held))
         (eq (kind-form (node-kind listed)) :bounded))))

(defun end-guarded-line (line)
  "A line without its end gets one. All of them are lines of the program."
  (let ((text (node-text line nil)))
    (unless (and (plusp (length text))
                 (char= (char text (1- (length text))) #\Newline))
      (setf (node-parts line) (append (node-parts line) (list (format nil "~%")))))

    (setf (node-role line) :line)

    line))

(defun list-length-lines (hunt listed size room depth)
  "What stands behind a question about a length: a change now and then, and reads of items."
  (let* ((writer (hunt-writer hunt))
         (lines '()))
    (when (and (is-likely writer 0.5d0) (may-change-list listed))
      (push (write-list-change hunt listed) lines))

    (setf lines (append lines
                        (write-statements writer (draw-from writer 0 1) (1- room) (1- depth))))

    (dotimes (turn (draw-from writer 1 3))
      (setf lines (append lines (list (write-item-read hunt listed size)))))

    lines))

(defun write-length-when (hunt listed room depth)
  (let* ((writer (hunt-writer hunt))
         (size (draw-from writer 0 (min (kind-count (node-kind listed)) 4)))
         (sign (pick writer '(">" ">=" "==")))
         (test (make-node (list "length(" listed (format nil ") ~a ~d" sign size))
                          'work-length-test
                          (list (find-sign-work sign) listed size)
                          :kind *bool-kind*))
         (mark (mark-scope writer))
         (spoken (length (hunt-focus hunt)))
         (lines (list-length-lines hunt listed size room depth)))
    (forget-names writer mark)
    (setf (fill-pointer (hunt-focus hunt)) spoken)

    (let ((ended (mapcar #'end-guarded-line lines)))
      (write-truth-when test
                        (write-block (append ended (list (write-nothing-line))) nil)
                        (write-nothing)))))

(defun write-length-guard (hunt room depth)
  "Asks how long a list is, may change the list, and then reads an item of it."
  (let ((listed (choose-queried-list (hunt-writer hunt))))
    (when (and listed (member (kind-form (kind-item (node-kind listed))) '(:number :bool)))
      (write-length-when hunt listed room depth))))

(defun write-leave (hunt)
  "Leaves the function early, so that the rest of it knows more."
  (let* ((writer (hunt-writer hunt))
         (node (choose-number hunt :depth 1 :is-signed (is-likely writer 0.4d0)))
         (result (mode-result (writer-mode writer))))
    (when (and node result)
      (note-place hunt node)

      (let ((fails (nth-value 1 (write-test hunt node)))
            (value (write-value writer result 1)))
        (make-node (list "when " fails (format nil " {~%true -> ret ") value
                         (format nil "~%false -> none~%}"))
                   'work-leave
                   (list fails value)
                   :role :line)))))
