;;;; Loops with a total, and a var that a row or a loop changes.

(in-package :numbers-made)

(defun add-index-name (maker index kind-name low high)
  "The index of a loop, read as a number of the kind."
  (add-name maker (make-part (format nil "(~a as ~a)" index kind-name)
                             (lambda (names)
                               (look-up index names))
                             low
                             high
                             :kind (find-whole-kind kind-name))))

(defun add-to-total (maker step held kind)
  "A body of two lines that adds what the step gives to the total."
  (let* ((text (format nil "added: ~a = ~a~%        (~a +% added)"
                       (number-kind-name kind) (part-text step) (part-text held)))
         (made (make-part text
                          (lambda (names)
                            (let* ((total (run-part held names))
                                   (more (run-part step names)))
                              (wrap-to-kind (+ total more) kind)))
                          0
                          0)))
    (setf (part-text made) (replace-text (part-text made) "added" (new-name maker "n")))

    made))

(defun replace-text (text old new)
  (with-output-to-string (stream)
    (loop for start = 0 then (+ place (length old))
          for place = (search old text :start2 start)
          do (write-string text stream :start start :end place)
          while place
          do (write-string new stream))))

(defun run-loop (first-part body names index total low end)
  (let ((inside (acons total (run-part first-part names) names)))
    (loop for place from low to end
          do (setf inside (acons index place inside))
             (setf inside (acons total (run-part body inside) inside)))

    (look-up total inside)))

(defun make-loop-body (maker kind depth)
  "The body of a loop, which sees the total as the last name."
  (let ((body (if (is-likely maker 0.5d0)
                  (write-rows maker kind 1)
                  (settle-part maker kind depth))))
    (if (and (is-likely maker 0.4d0) (eq (number-kind-form kind) :whole))
        (let ((names (maker-names maker)))
          (add-to-total maker body (aref names (1- (length names))) kind))
        body)))

(defun write-loop (maker kind depth)
  "A for with a total, or NIL."
  (let* ((index (new-name maker "index_"))
         (total (new-name maker "total_"))
         (first-part (settle-part maker kind 1))
         (end (pick maker '(0 1 3 7 8 15 20)))
         (low (pick maker '(0 0 1 5)))
         (mark (mark-names maker)))
    (add-index-name maker index "u64" low (max low end))
    (add-index-name maker index "u8" low (max low end))
    (name-part maker total kind)

    (let ((body (make-loop-body maker kind depth)))
      (forget-names maker mark)

      (when (search total (part-text body))
        (make-part (format nil
                           "for ~a in ~d..~d, reduce ~a: ~a = ~a {~%        ~a~%    }"
                           (if (search index (part-text body)) index "_")
                           low end total (number-kind-name kind)
                           (part-text first-part) (part-text body))
                   (lambda (names)
                     (run-loop first-part body names index total low end))
                   (number-kind-low kind)
                   (number-kind-high kind)
                   :kind kind)))))

(defun print-row-text (name test second-part)
  (if test
      (format nil "    when ~a {~%        true -> ~a = ~a~%        false -> none~%    }~%"
              (part-text test) name (part-text second-part))
      (format nil "    ~a = ~a~%" name (part-text second-part))))

(defun make-loop-over (maker name kind)
  "A loop that changes the var, if one comes: its text, its body and the name of its index."
  (let ((index (new-name maker "index_"))
        (end (pick maker '(0 1 2 7 8 11))))
    (if (is-likely maker 0.5d0)
        (let ((inside (mark-names maker)))
          (add-index-name maker index "u32" 0 end)

          (let ((body (settle-part maker kind 2)))
            (forget-names maker inside)

            (values (format nil "    for ~a in 0..~d {~%        ~a = ~a~%    }~%"
                            (if (search index (part-text body)) index "_")
                            end name (part-text body))
                    body
                    index
                    end)))
        (values "" nil index end))))

(defun make-changes (name first-part test second-part body index end)
  "What the var holds after the row and the loop."
  (lambda (names)
    (let ((inside (acons name (run-part first-part names) names)))
      (when (or (not test) (run-part test inside))
        (setf inside (acons name (run-part second-part inside) inside)))

      (when body
        (loop for place from 0 to end
              do (setf inside (acons index place inside))
                 (setf inside (acons name (run-part body inside) inside))))

      (look-up name inside))))

(defun write-changed (maker kind)
  "A var that a row or a loop changes: its name, text and what it gives."
  (let* ((name (new-name maker "n"))
         (first-part (settle-part maker kind 1))
         (text (format nil "    var ~a: ~a = ~a~%"
                       name (number-kind-name kind) (part-text first-part)))
         (mark (mark-names maker)))
    (name-part maker name kind)

    (if (and (eq (number-kind-form kind) :whole) (is-likely maker 0.4d0))
        (write-held-inside maker name kind first-part text mark)
        (let* ((test (when (is-likely maker 0.6d0)
                       (make-truth maker 2)))
               (second-part (settle-part maker kind 2)))
          (setf text (concatenate 'string text (print-row-text name test second-part)))

          (multiple-value-bind (loop-text body index end) (make-loop-over maker name kind)
            (forget-names maker mark)
            (name-part maker name kind)

            (values name
                    (concatenate 'string text loop-text)
                    (make-changes name first-part test second-part body index end)))))))

(defun make-new-value-of-row (maker kind)
  "What a row puts into the var, or NIL when it leaves it."
  (cond
    ((is-likely maker 0.5d0) nil)
    ((is-likely maker 0.5d0)
     (make-number-part (edge maker (number-kind-low kind) (number-kind-high kind)) kind))
    (t (settle-part maker kind 1))))

(defun write-held-rows (maker name kind)
  "The rows of a when on the var itself: their texts and ranges."
  (let* ((place (1- (length (maker-names maker))))
         (whole (aref (maker-names maker) place))
         (ranges (list-held-ends maker kind))
         (lines '())
         (rows '()))
    (loop for (start . end) in ranges
          do (setf (aref (maker-names maker) place)
                   (make-part name (part-work whole) start end :kind kind))
             (let ((value (make-new-value-of-row maker kind)))
               (push (format nil "        ~a -> ~a~%"
                             (if (= start end)
                                 (format nil "~d" start)
                                 (format nil "~d..~d" start end))
                             (if value
                                 (format nil "~a = ~a" name (part-text value))
                                 "none"))
                     lines)
               (push (list start end value) rows)))

    (values (format nil "~{~a~}" (nreverse lines)) (nreverse rows))))

(defun list-held-ends (maker kind)
  (let* ((low (number-kind-low kind))
         (high (number-kind-high kind))
         (drawn (loop repeat (pick maker '(1 2 2 3))
                      collect (edge maker low high)))
         (cuts (sort (remove high (remove-duplicates drawn)) #'<)))
    (dolist (cut-at cuts)
      (vector-push-extend cut-at (maker-recent maker)))

    (loop for start in (cons low (mapcar #'1+ cuts))
          for end in (append cuts (list high))
          collect (cons start end))))

(defun run-held-rows (name first-part rows names)
  (let ((held (run-part first-part names)))
    (loop for (start end value) in rows
          when (<= start held end)
            do (return-from run-held-rows
                 (if value
                     (run-part value (acons name held names))
                     held)))

    (error "no row of ~a holds ~a" name held)))

(defun write-held-inside (maker name kind first-part text mark)
  "A var that a when on itself puts right in some rows."
  (multiple-value-bind (lines rows) (write-held-rows maker name kind)
    (forget-names maker mark)
    (name-part maker name kind)

    (values name
            (format nil "~a    when ~a {~%~a    }~%" text name lines)
            (lambda (names)
              (run-held-rows name first-part rows names)))))
