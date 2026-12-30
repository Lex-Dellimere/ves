;;;; Functions on lists, records, choices and tuples, from the programs of random expressions.

(defpackage :values-parts
  (:use :cl :ves-base/seeded-random :more-random :expressions-types)
  (:import-from :expressions-nodes
                #:node-low #:routine-name #:routine-parameters #:routine-result
                #:routine-prints #:parameter-mode #:parameter-kind #:draft-tables
                #:draft-items)
  (:import-from :expressions-model
                #:make-state #:run-node #:picked-case #:picked-held #:model-fault #:too-long
                #:missing-name)
  (:import-from :expressions-writer
                #:make-program-writer #:writer-source #:writer-count #:writer-declared
                #:writer-draft #:writer-count-kind #:declared-functions #:declare-types
                #:declare-tables #:write-secret #:write-function #:write-literal-in
                #:write-shown)
  (:import-from :expressions-text #:node-text #:print-draft)
  (:import-from :values-draft
                #:draft-others #:make-kind-rules #:no-answer #:new-draft-name #:add-item
                #:add-body-line #:add-atomic #:read-whole-number)
  (:import-from :values-uses #:make-known #:known-text #:make-example))

(in-package :values-parts)

;; Far above the names of the program, so that the names in the lines that print do not clash.
(defparameter *first-shown-name* 100000)

(defparameter *samples-of-each* 3)

(defparameter *tries* 12)

(defun is-number-or-truth (kind)
  (member (kind-form kind) '(:number :bool)))

(defun print-record-value (draft kind value inner)
  (format nil "~a { ~{~a~^, ~} }"
          (kind-name kind)
          (loop for (name . field) in (kind-fields kind)
                for item across value
                collect (format nil "~a = ~a" name (funcall inner draft field item)))))

(defun print-list-value (draft kind value inner)
  (let ((text (format nil "[~{~a~^, ~}]"
                      (loop for item across value
                            collect (funcall inner draft (kind-item kind) item)))))
    (if (kind-plain kind)
        (format nil "(~a as ~a)" text (kind-name kind))
        text)))

(defun print-bounded-value (draft kind value)
  "A bounded list is kept from an array outside every function."
  (if (zerop (length value))
      "Bounded()"
      (let ((name (new-draft-name draft "kept"))
            (items (loop for item across value
                         collect (print-written-value draft (kind-item kind) item))))
        (add-item draft (format nil "~a: [~a; ~d] = [~{~a~^, ~}]~%~%"
                                name (kind-name (kind-item kind)) (length value) items))

        (format nil "keep(~a, (_) -> true)" name))))

(defun print-case-value (draft kind value inner)
  (destructuring-bind (name . held)
      (assoc (picked-case value) (kind-cases kind) :test #'string=)
    (if held
        (format nil "~a(~a)" name (funcall inner draft held (picked-held value)))
        name)))

(defun print-whole-value (draft kind value inner)
  "A value that holds others, which the given function writes."
  (ecase (kind-form kind)
    (:bool (if value "true" "false"))
    (:record (print-record-value draft kind value inner))
    (:tuple (format nil "(~{~a~^, ~})"
                    (loop for held in (kind-items kind)
                          for item across value
                          collect (funcall inner draft held item))))
    ((:array :view) (print-list-value draft kind value inner))
    (:bounded (print-bounded-value draft kind value))
    (:choice (print-case-value draft kind value inner))))

(defun print-written-value (draft kind value)
  (if (eq (kind-form kind) :number)
      (if (minusp value)
          (format nil "(~d)" value)
          (format nil "~d" value))
      (print-whole-value draft kind value #'print-written-value)))

(defun print-seen-value (draft kind value)
  "A value that the program reads as it runs."
  (case (kind-form kind)
    (:number
     (let ((text (read-whole-number draft value (kind-bits kind) (kind-is-signed kind))))
       (if (eq kind (find-base kind))
           text
           (format nil "clamp(~a, ~a)" text (kind-name kind)))))
    (:bool (format nil "(~a == 1)" (add-atomic draft "u8" (if value 1 0))))
    (t (print-whole-value draft kind value #'print-seen-value))))

(defun show-kind-value (draft helper text kind value)
  "Adds the lines that print the value and gives what they print."
  (multiple-value-bind (lines printer) (write-shown helper text kind)
    (dolist (line lines)
      (add-body-line draft line))

    (with-output-to-string (stream)
      (expressions-model::show printer value stream))))

(defun make-rules (helper)
  (make-kind-rules :name #'kind-name
                   :is-total (lambda (kind) (eq (kind-form kind) :number))
                   :is-checked #'is-number-or-truth
                   :is-loop #'is-number-or-truth
                   :written #'print-written-value
                   :seen #'print-seen-value
                   :show (lambda (draft text kind value)
                           (show-kind-value draft helper text kind value))))

(defun sample-list (writer kind count)
  (coerce (loop repeat count
                collect (sample-part writer (kind-item kind)))
          'simple-vector))

(defun sample-record (writer kind)
  (let ((made (coerce (loop for (nil . field) in (kind-fields kind)
                            collect (sample-part writer field))
                      'simple-vector))
        (rule (kind-rule kind)))
    (when (and rule (> (svref made (car rule)) (svref made (cdr rule))))
      (rotatef (svref made (car rule)) (svref made (cdr rule))))

    made))

(defun sample-part (writer kind)
  "A value of any kind, with a list that is seldom empty."
  (let ((source (writer-source writer)))
    (ecase (kind-form kind)
      (:number (node-low (write-literal-in writer (kind-low kind) (kind-high kind))))
      (:bool (< (draw-fraction source) 0.5d0))
      (:record (sample-record writer kind))
      (:tuple (coerce (loop for held in (kind-items kind)
                            collect (sample-part writer held))
                      'simple-vector))
      (:array (sample-list writer kind (kind-count kind)))
      ((:view :bounded)
       (sample-list writer kind (draw-inclusive source 1 (min (kind-count kind) 5))))
      (:choice
       (destructuring-bind (name . held) (choose source (kind-cases kind))
         (expressions-model::make-picked name (when held
                                                (sample-part writer held))))))))

(defun write-types-and-functions (seed)
  (let* ((writer (make-program-writer seed))
         (source (writer-source writer)))
    (declare-types writer)
    (declare-tables writer)

    (when (is-chosen source 0.3d0)
      (write-secret writer))

    (loop repeat (draw-inclusive source 1 4)
          do (write-function writer))

    writer))

(defun work-out-fixed (writer)
  "The values outside every function."
  (let ((fixed (expressions-model::make-names)))
    (loop for (name . value) across (draft-tables (writer-draft writer))
          do (setf (gethash name fixed) (run-node value (make-state fixed))))

    fixed))

(defun is-pure (held)
  "Whether the function only gives a value and takes copies."
  (and held
       (routine-result held)
       (not (routine-prints held))
       (every (lambda (parameter)
                (member (parameter-mode parameter) '("" "copy") :test #'string=))
              (routine-parameters held))))

(defun draw-arguments (writer held)
  (let ((arguments (loop for parameter in (routine-parameters held)
                         collect (sample-part writer (parameter-kind parameter)))))
    (when (eq (parameter-kind (first (routine-parameters held))) (writer-count-kind writer))
      (setf (first arguments) (draw-inclusive (writer-source writer) 0 12)))

    arguments))

(defun try-sample (writer fixed held)
  "Arguments with what the function gives for them, or nil when they make a fault."
  (let ((arguments (draw-arguments writer held)))
    (handler-case
        (make-example :arguments arguments
                      :value (values (expressions-model::enter-routine
                                      (make-state fixed) held arguments)))
      ((or model-fault too-long) () nil)
      (storage-condition () nil))))

(defun choose-samples (writer fixed held)
  (let ((samples '()))
    (loop repeat *tries*
          while (< (length samples) *samples-of-each*)
          do (let ((sample (try-sample writer fixed held)))
               (when sample
                 (push sample samples))))

    (nreverse samples)))

(defun take-first-word (text)
  (subseq text 0 (position-if-not (lambda (character)
                                    (or (alphanumericp character) (char= character #\_)))
                                  text)))

(defun count-calls (name text)
  "How often the name stands before an opening parenthesis, as a word of its own."
  (let ((call (format nil "~a(" name)))
    (loop for place = (search call text) then (search call text :start2 (1+ place))
          while place
          count (not (and (> place 0)
                          (let ((before (char text (1- place))))
                            (or (alphanumericp before) (char= before #\_))))))))

(defun make-function-entry (writer fixed text held)
  "The function with its samples, or nil when it is not pure or has none."
  (when (is-pure held)
    (let ((samples (choose-samples writer fixed held)))
      (when samples
        (let ((name (routine-name held)))
          (cons (make-known :name name
                            :takes (mapcar #'parameter-kind (routine-parameters held))
                            :gives (routine-result held)
                            :text text
                            :calls-itself (> (count-calls name text) 1))
                samples))))))

(defun list-item-texts (writer)
  "The text of each declaration, with the names that no line reads."
  (multiple-value-bind (program unread) (print-draft (writer-draft writer))
    (declare (ignore program))

    (loop for item across (draft-items (writer-draft writer))
          collect (node-text item unread))))

(defun add-generics (head functions)
  (let ((is-generic (search "_of(" (format nil "~a~{~a~}"
                                           head
                                           (loop for (held) in functions
                                                 collect (known-text held))))))
    (if is-generic
        (concatenate 'string expressions-text::*generics* head)
        head)))

(defun split-functions (writer)
  "The head of the source and the functions that are worked out."
  (let* ((texts (list-item-texts writer))
         (fixed (work-out-fixed writer))
         (declared (coerce (declared-functions (writer-declared writer)) 'list))
         (head '())
         (functions '()))
    (dolist (text texts)
      (let* ((held (find (take-first-word text) declared :key #'routine-name :test #'string=))
             (entry (make-function-entry writer fixed text held)))
        (if entry
            (push entry functions)
            (push text head))))

    (setf functions (nreverse functions))

    (values (add-generics (format nil "~{~a~}" (nreverse head)) functions) functions)))

(defun write-part-functions (seed draft)
  "The head of the source and the functions on lists, records, choices and tuples of a seed."
  ;; The writer of expressions keeps a width of its own, which --target does not set.
  (let* ((*address-bits* numbers-model:*address-bits*)
         (helper (make-program-writer seed)))
    (setf (writer-count helper) *first-shown-name*)
    (setf (draft-others draft) (make-rules helper))

    (handler-case (split-functions (write-types-and-functions seed))
      (model-fault () (error 'no-answer :name "Fault"))
      (too-long () (error 'no-answer :name "TooLong"))
      (missing-name () (error 'no-answer :name "KeyError"))
      (storage-condition () (error 'no-answer :name "RecursionError")))))

(setf values:*write-parts* #'write-part-functions)
