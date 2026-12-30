;;;; Declares the types of a program and its values outside every function.

(in-package :expressions-writer)

(defun add-declaration (writer parts)
  "A part of the program outside the reactors, which the reducer may drop as a whole."
  (add-item (make-node parts 'work-nothing '() :role :item)
            (draft-items (writer-draft writer))))

(defun declare-ruled-type (writer)
  (let* ((base (pick writer *plain-kinds*))
         (one (node-low (write-literal-in writer (kind-low base) (kind-high base))))
         (two (node-low (write-literal-in writer (kind-low base) (kind-high base))))
         (low (min one two))
         (high (max one two)))
    (unless (or (= low high) (and (= low (kind-low base)) (= high (kind-high base))))
      (let ((name (new-name writer "Ruled")))
        (add-item (make-number-kind name
                                    (kind-bits base)
                                    (kind-is-signed base)
                                    :low low
                                    :high high
                                    :base base)
                  (declared-ruled (writer-declared writer)))
        (add-declaration writer (list (format nil "type ~a: ~a ? ~d..~d~%~%"
                                              name (kind-name base) low high)))))))

(defun declare-named-array (writer)
  (let* ((item (pick-kind writer 0))
         (plain (array-of item (pick writer '(1 2 4 6))))
         (name (new-name writer "List")))
    (add-item (make-named-array name plain) (declared-named-arrays (writer-declared writer)))
    (add-declaration writer (list (format nil "type ~a: ~a~%~%" name (kind-name plain))))))

(defun pick-fields (writer)
  (loop repeat (draw-from writer 1 5)
        collect (let ((field (new-name writer "field_")))
                  (cons field (pick-kind writer 1)))))

(defun print-record (name fields rule)
  (format nil "type ~a: record {~%~{~a~}}~@[ ? ~a~]~%~%"
          name
          (loop for (field . kind) in fields
                collect (format nil "    ~a: ~a~%" field (kind-name kind)))
          (when rule
            (format nil "~a <= ~a" (car (nth (car rule) fields)) (car (nth (cdr rule) fields))))))

(defun declare-record (writer)
  "A record, now and then with a rule between two more fields."
  (let* ((name (new-name writer "Record"))
         (fields (pick-fields writer))
         (rule nil))
    (when (is-likely writer 0.25d0)
      (let* ((kind (pick-number-kind writer))
             (lower (new-name writer "field_"))
             (upper (new-name writer "field_")))
        (setf fields (append fields (list (cons lower kind) (cons upper kind))))
        (setf rule (cons (- (length fields) 2) (- (length fields) 1)))))

    (add-item (make-record-kind name fields rule) (declared-records (writer-declared writer)))
    (add-declaration writer (list (print-record name fields rule)))))

(defun pick-cases (writer)
  (loop repeat (draw-from writer 2 5)
        collect (let ((case-name (new-name writer "Case")))
                  (cons case-name (when (is-likely writer 0.4d0)
                                    (pick-kind writer 1))))))

(defun declare-choice (writer)
  (let* ((name (new-name writer "Choice"))
         (cases (pick-cases writer)))
    (add-item (make-choice-kind name cases) (declared-choices (writer-declared writer)))
    (add-declaration writer
                     (list (format nil "type ~a: choice -> u8 {~%~{~a~}}~%~%"
                                   name
                                   (loop for (case-name . kind) in cases
                                         collect (format nil "    ~a~@[: ~a~]~%"
                                                         case-name
                                                         (and kind (kind-name kind)))))))))

(defun declare-types (writer)
  (loop repeat (draw-from writer 0 3)
        do (declare-ruled-type writer))

  (loop repeat (pick writer '(0 0 1))
        do (declare-named-array writer))

  (loop repeat (draw-from writer 0 3)
        do (if (is-likely writer 0.5d0)
               (declare-record writer)
               (declare-choice writer)))

  (add-item (maybe-of (pick-number-kind writer)) (declared-choices (writer-declared writer))))

(defun add-table (writer name kind value)
  "A value outside every function, with its name."
  (add-item (cons name value) (draft-tables (writer-draft writer)))
  (add-name writer (make-scope-name name kind))
  (add-declaration writer (list (format nil "~a: ~a = " name (kind-name kind))
                                value
                                (format nil "~%~%"))))

(defun declare-tables (writer)
  (setf (mode-in-table (writer-mode writer)) t)

  (loop repeat (draw-from writer 0 3)
        do (let ((kind (pick-kind writer 1)))
             (unless (eq (kind-form kind) :bounded)
               (let* ((name (new-name writer "table_"))
                      (value (write-value writer kind 1)))
                 (add-table writer name kind value))))))

(defun write-known-call (writer held)
  "A call that the compiler works out, so no loop may stand in its arguments."
  (let ((mode (writer-mode writer)))
    (setf (mode-in-table mode) t)
    (setf (mode-loops mode) 9)

    (let ((value (write-call writer held 2)))
      (setf (mode-loops mode) 0)
      (setf (mode-in-table mode) nil)

      value)))

(defun declare-known (writer)
  "Values outside every function, which the compiler works out itself."
  (loop for held across (copy-growing (declared-functions (writer-declared writer)))
        do (when (and (is-pure held) (is-likely writer 0.5d0))
             (let* ((value (write-known-call writer held))
                    (name (new-name writer "known_")))
               (add-table writer name (routine-result held) value)))))
