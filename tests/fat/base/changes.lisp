;;;; Appends to files: the command for each, and the files that they leave.

(in-package :card-tests)

(defstruct change
  name
  seed
  count)

(defun list-changes (&rest rows)
  "Makes changes from lists of a name, a seed and a count of bytes."
  (loop for (name seed count) in rows
        collect (make-change :name name :seed seed :count count)))

(defun write-command (change)
  (format nil
          "append ~a ~a 300 ~a"
          (change-count change)
          (change-seed change)
          (change-name change)))

(defun make-change-content (change)
  (make-content (change-seed change) (change-count change)))

(defun add-changes (files changes)
  "Gives the files as they are once the changes are done."
  (let ((changed (copy-files files)))
    (dolist (change changes changed)
      (append-content changed (change-name change) (make-change-content change)))))
