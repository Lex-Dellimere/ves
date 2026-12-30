;;;; What the page shows of a type: the cases of a choice, or the fields of a record.

(in-package :library-reference)

(defun find-parts (code)
  "The cases of a choice, or the fields of a record or a layout with their types."
  (let ((found (find-match "(?s)\\A\\s*type \\w+.*?: (choice|record|layout).*?\\{\\n(.*?)\\n    \\}"
                           code)))
    (if (not found)
        ""
        (let ((lines (mapcar (lambda (line)
                               (string-trim '(#\Space #\Tab) line))
                             (split-text (third found) (string #\Newline)))))
          (when (string= (second found) "layout")
            (setf lines (loop for line in lines
                              when (contains " at " line)
                                collect (first (split-text line " at ")))))

          (format nil " { ~{~A~^, ~} }" (remove "" lines :test #'string=))))))
