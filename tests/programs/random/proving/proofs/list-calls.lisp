;;;; Calls with written functions on arrays and records: an early return, a change and a copy.

(in-package :proofs-claims)

(defun is-called-array (kind)
  "A plain array of numbers that hold up to 127 at least."
  (and (eq (kind-form kind) :array)
       (is-number-kind (kind-item kind))
       (not (kind-base (kind-item kind)))
       (>= (kind-high (kind-item kind)) 127)
       (not (kind-plain kind))))

(defun write-early-truth (hunt item target)
  "A test of one item and its name, now and then one that writes."
  (let* ((writer (hunt-writer hunt))
         (mark (mark-scope writer))
         (given (new-name writer "each_")))
    (add-name writer (make-scope-name given item))

    (let ((body (write-truth writer 1)))
      (forget-names writer mark)

      (if (is-likely writer 0.5d0)
          (multiple-value-bind (written names)
              (write-body hunt item 1 (write-part-of target "[0]"))
            (values (make-node (list written " > 5")
                               'work-above
                               (list written 5)
                               :kind *bool-kind*)
                    (first names)))
          (values body given)))))

(defun write-early-call (hunt target made)
  (let* ((item (kind-item (node-kind target)))
         (plain (kind-name item)))
    (multiple-value-bind (body given) (write-early-truth hunt item target)
      (let ((name (format nil "early_~a" plain)))
        (add-helper hunt name (print-early-helper name plain))

        (write-name-result
         hunt
         made
         item
         (list (format nil "~a(" name) target (format nil ", (~a) -> " given) body ")")
         (list 'act-early target body given))))))

(defun write-mapping-call (hunt target body given)
  (let* ((plain (kind-name (kind-item (node-kind target))))
         (name (format nil "list_~a" plain)))
    (add-helper hunt name (print-list-helper name plain))

    (make-node (list (format nil "~a(" name) target (format nil ", (~a) -> " (first given))
                     body ")")
               'work-map-in-place
               (list target body given)
               :role :line)))

(defun write-copy-call (hunt target made body given)
  (let* ((listed (node-kind target))
         (item (kind-item listed))
         (size (kind-count listed))
         (name (format nil "copy_~d_~a" size (kind-name item))))
    (add-helper hunt name (print-copy-helper name (kind-name item) size))

    (write-name-result
     hunt
     made
     item
     (list (format nil "~a(" name) target (format nil ", (~a) -> " (first given)) body ")")
     (list 'act-copy target body given))))

(defun write-list-call (hunt way)
  "A call on an array: early return from it, a change of every item or a copy, or NIL."
  (let* ((writer (hunt-writer hunt))
         (is-change (string= way "list"))
         (target (choose-place writer #'is-called-array 1 :changes is-change)))
    (when target
      (set-place-hidden target is-change)

      (let ((made (new-name writer "made_"))
            (item (kind-item (node-kind target))))
        (if (string= way "early")
            (write-early-call hunt target made)
            (multiple-value-bind (body given)
                (write-body hunt item 1 (when is-change (write-part-of target "[0]")))
              (set-place-hidden target nil)

              (if is-change
                  (write-mapping-call hunt target body given)
                  (write-copy-call hunt target made body given))))))))

(defun is-wide-field (entry)
  "A field of a plain number type without a sign that holds up to 127 at least."
  (let ((kind (cdr entry)))
    (and (is-number-kind kind)
         (not (kind-base kind))
         (>= (kind-high kind) 127)
         (= (kind-low kind) 0))))

(defun is-called-record (kind)
  (and (eq (kind-form kind) :record)
       (not (kind-rule kind))
       (some #'is-wide-field (kind-fields kind))))

(defun add-record-helper (hunt record field kind is-change)
  (let ((name (format nil "record_~:[copy~;change~]_~a_~a"
                      is-change (string-downcase (kind-name record)) field))
        (mode (if is-change "change" "copy")))
    (add-late-helper hunt
                     name
                     (print-record-helper name mode (kind-name record) (kind-name kind) field))

    name))

(defun write-field-call (hunt target place is-change)
  (let ((record (node-kind target)))
    (destructuring-bind (field . kind) (nth place (kind-fields record))
      (set-place-hidden target is-change)

      (multiple-value-bind (body given)
          (write-body hunt kind 1 (when is-change
                                    (write-part-of target (format nil ".~a" field))))
        (set-place-hidden target nil)

        (let ((name (add-record-helper hunt record field kind is-change)))
          (write-name-result
           hunt
           (new-name (hunt-writer hunt) "made_")
           kind
           (list (format nil "~a(" name) target (format nil ", (~a) -> " (first given)) body ")")
           (list 'act-record target place body given is-change)))))))

(defun write-record-call (hunt)
  "A record passed as copy or change, with a question about a field before the call, or NIL."
  (let* ((writer (hunt-writer hunt))
         (is-change (is-likely writer 0.6d0))
         (target (choose-place writer #'is-called-record 1 :changes is-change)))
    (when target
      (let ((places (loop for entry in (kind-fields (node-kind target))
                          for place from 0
                          when (is-wide-field entry)
                            collect place)))
        (write-field-call hunt target (pick writer places) is-change)))))
