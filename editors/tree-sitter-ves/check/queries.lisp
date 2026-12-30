;;;; Reads the conditions and settings of a query, which the library leaves to the editor.

(defpackage :ves-editors/queries
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:list-word-conditions
           #:list-indent-settings #:indent-setting-opening #:holds-for))

(in-package :ves-editors/queries)

(defstruct indent-setting
  "opening: the bracket that align goes by, or NIL. refused-name, refused-start: a match does not
count when the node with this name starts with this pattern."
  opening refused-name refused-start)

(defun drop-comments (query)
  (replace-matches "(?m)^;.*$" query ""))

(defun list-patterns (query)
  "The text of each pattern of a query, in the order the library numbers them."
  (let ((text (drop-comments query))
        (patterns '())
        (depth 0)
        (start 0))
    (cl-ppcre:do-matches (match-start match-end "\"(?:\\\\.|[^\"\\\\])*\"|[(\\[]|[)\\]]" text)
      (case (char text match-start)
        ((#\( #\[)
         (when (zerop depth)
           (setf start match-start))

         (incf depth))
        ((#\) #\])
         (decf depth)

         (when (zerop depth)
           (push (subseq text start match-end) patterns)))))

    (reverse patterns)))

(defun make-word-condition (pattern)
  "A function that says whether the any-of condition of a pattern holds for a word."
  (let ((found (find-match "#(not-)?any-of\\? @\\S+([^)]*)\\)" pattern)))
    (if found
        (destructuring-bind (inverted listed) (rest found)
          (let ((words (mapcar #'second (find-matches "\"(\\w+)\"" listed))))
            (lambda (word)
              (eq (null (member word words :test #'string=))
                  (and inverted t)))))
        (constantly t))))

(defun list-word-conditions (query)
  "One function for each pattern of the query, as a vector."
  (map 'vector #'make-word-condition (list-patterns query)))

(defun read-lua-pattern (text)
  "The regular expression of a Lua pattern that holds only plain letters and %s."
  (replace-matches "%(.)"
                   (replace-text text "\\n" (string #\Newline))
                   (lambda (found)
                     (if (string= (second found) "s")
                         "\\s"
                         (quote-pattern (second found))))))

(defun read-indent-setting (pattern)
  (let ((opening (find-match "#set! indent\\.open_delimiter \"([^\"]+)\"" pattern))
        (refused (find-match "#not-lua-match\\? @(\\S+) \"([^\"]*)\"" pattern)))
    (make-indent-setting :opening (second opening)
                         :refused-name (second refused)
                         :refused-start (and refused
                                             (format nil "\\A(?:~A)"
                                                     (read-lua-pattern (third refused)))))))

(defun list-indent-settings (query)
  "What align goes by and which matches count, for each pattern of the query, as a vector."
  (map 'vector #'read-indent-setting (list-patterns query)))

(defun holds-for (setting name text)
  "Whether a match counts in which the node with this name has this text."
  (not (and (equal name (indent-setting-refused-name setting))
            (find-match (indent-setting-refused-start setting) text))))
