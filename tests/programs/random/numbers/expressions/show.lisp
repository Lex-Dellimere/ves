;;;; The lines that print a value of any type, with the printer of the model for them.

(in-package :expressions-writer)

(defun write-shown-number (text kind)
  (values (list (format nil "Show::~a(out, ~a)~%"
                        (if (kind-is-signed kind) "number" "unsigned")
                        text))
          (list 'show-number)))

(defun write-shown-record (writer text kind)
  (let ((lines '())
        (printers '()))
    (loop for (name . field) in (kind-fields kind)
          do (multiple-value-bind (more printer)
                 (write-shown writer (format nil "~a.~a" text name) field)
               (setf lines (append lines more))
               (push printer printers)))

    (values lines (list 'show-fields (nreverse printers)))))

(defun write-shown-tuple (writer text kind)
  (let ((names (loop repeat (length (kind-items kind))
                     collect (new-name writer "shown_")))
        (lines '())
        (printers '()))
    (loop for name in names
          for item in (kind-items kind)
          do (multiple-value-bind (more printer) (write-shown writer name item)
               (setf lines (append lines more))
               (push printer printers)))

    (values (cons (format nil "(~{~a~^, ~}) = ~a~%" names text) lines)
            (list 'show-fields (nreverse printers)))))

(defun write-shown-list (writer text kind)
  (let ((name (new-name writer "shown_")))
    (multiple-value-bind (lines printer) (write-shown writer name (kind-item kind))
      (values (append (list (format nil "for ~a in ~a {~%" name text))
                      lines
                      (list (format nil "}~%")))
              (list 'show-items printer)))))

(defun write-shown-case (writer case-name held number)
  "The row of a case, and what the printer holds for it."
  (if (not held)
      (values (list (format nil "~a -> Show::unsigned(out, ~d)~%" case-name number))
              (list case-name number nil))
      (let ((bound (new-name writer "shown_")))
        (multiple-value-bind (lines printer) (write-shown writer bound held)
          (values (append (list (format nil "~a(~a) -> {~%Show::unsigned(out, ~d)~%"
                                        case-name bound number))
                          lines
                          (list (format nil "}~%")))
                  (list case-name number printer))))))

(defun write-shown-choice (writer text kind)
  (let ((lines (list (format nil "when ~a {~%" text)))
        (table '()))
    (loop for (case-name . held) in (kind-cases kind)
          for number from 0
          do (multiple-value-bind (more entry) (write-shown-case writer case-name held number)
               (setf lines (append lines more))
               (push entry table)))

    (values (append lines (list (format nil "}~%")))
            (list 'show-case (nreverse table)))))

(defun write-shown (writer text kind)
  (case (kind-form kind)
    (:number (write-shown-number text kind))
    (:bool (values (list (format nil "Show::truth(out, ~a)~%" text)) (list 'show-truth)))
    (:record (write-shown-record writer text kind))
    (:tuple (write-shown-tuple writer text kind))
    ((:array :bounded :view) (write-shown-list writer text kind))
    (t (write-shown-choice writer text kind))))

(defun write-show-line (writer held)
  (multiple-value-bind (lines printer)
      (write-shown writer (scope-name-text held) (scope-name-kind held))
    (make-node (list (format nil "~{~a~}" lines) (format nil "Show::line(out)~%"))
               'work-show-line
               (list printer (scope-name-text held))
               :role :line)))
