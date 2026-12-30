;;;; Writes docs/library.md from the sources, a line for every public type and function.

;; With --check it changes nothing, and fails when the page does not match the sources.

(require :base (merge-pathnames "../crypto/base.lisp" *load-truename*))
(require :declarations (merge-pathnames "../crypto/runs/declarations.lisp" *load-truename*))

(defpackage :library-reference
  (:use :cl :ves-base :ves-base/patterns :declarations))

(in-package :library-reference)

(ves-loader:load-parts "types" "chips" "fill" "groups")

(defparameter *root* (environment-text "ROOT" (project-path "")))
(defparameter *page* (join-path *root* "docs/library.md"))

(defun read-module-name (text)
  (second (find-match "(?m)^module ([\\w:]+) \\{" text)))

(defun is-inner (module declared)
  "Whether the module shows this name to the library alone."
  (some (lambda (start) (starts-with start declared))
        (rest (assoc module *inner* :test #'string=))))

(defun describe-entry (module kind words code)
  "The line of a public thing, or NIL if the page leaves it out."
  (let* ((signature (find-signature code))
         (declared (if (string= kind "function")
                       signature
                       (concatenate 'string
                                    (first (split-text signature " = "))
                                    (find-parts code))))
         (is-named (and (starts-with "Chips::" module)
                        (match-whole "[a-z]\\w*: [A-Z]\\w*" declared))))
    (unless (or is-named (is-inner module declared))
      (format nil "- `~A`: ~A" declared (find-first-sentence words)))))

(defun describe-words (words)
  "The text of a module: its prose filled again, and its lines of code as they are."
  (destructuring-bind (whole prose code)
      (find-match "(?s)\\A(.*?)(?:\\n\\n((?:    ).*?))?\\s*\\z" words)
    (declare (ignore whole))
    (let ((filled (fill-text (join-texts (split-words prose) " ") 100)))
      (if code
          (format nil "~A~%~%```~%~A~%```" filled (replace-matches "(?m)^    " code ""))
          filled))))

(defun describe-module (path)
  "The whole doc of the module, and one line for each public thing that a program uses."
  (let* ((text (read-text path))
         (name (read-module-name text))
         (doc "")
         (entries nil))
    (loop for (kind words code) in (list-doc-blocks text)
          do (cond ((string= kind "module")
                    (setf doc (describe-words words)))
                   ((is-public code)
                    (let ((entry (describe-entry name kind words code)))
                      (when entry
                        (push entry entries))))))

    (setf entries (reverse entries))

    (when (starts-with "Chips::" name)
      (setf entries (append (list-device-lines text) entries (list-layout-lines text))))

    (format nil "~{~A~^~%~}~%"
            (append (list (format nil "### ~A" name) "" doc "")
                    entries))))

(defun list-paths (pattern)
  "The files that a path with * in its last part names."
  (let ((folder (join-path *root* (folder-of pattern))))
    (mapcar (lambda (name) (join-path folder name))
            (list-files folder :pattern (base-name pattern)))))

(defun make-page ()
  (let ((parts (list *head*)))
    (loop for (title . patterns) in *groups*
          do (push (format nil "## ~A~%" title) parts)

             (dolist (pattern patterns)
               (dolist (path (list-paths pattern))
                 (push (describe-module path) parts))))

    (join-texts (remove "" (reverse parts) :test #'string=) (string #\Newline))))

(defun list-left-out ()
  "The modules directly in stdlib/ that no group of the page names."
  (let ((named (loop for (nil . patterns) in *groups*
                     append (loop for pattern in patterns
                                  append (list-paths pattern)))))
    (loop for name in (list-files (join-path *root* "stdlib") :pattern "*.ves")
          unless (or (member (join-path *root* "stdlib" name) named :test #'string=)
                     (member (base-name name ".ves") *own-pages* :test #'string=))
            collect name)))

(defun check-page ()
  (let ((is-same (and (is-file *page*) (string= (read-text *page*) (make-page)))))
    (print-line (if is-same
                    "docs/library.md matches the sources"
                    "run tests/library/reference.lisp"))

    (if is-same 0 1)))

(defun main (&key check)
  (let ((left-out (list-left-out)))
    (cond (left-out
           (format *error-output* "stdlib/~A is in no group of tests/library/groups.lisp~%"
                   (first left-out))
           1)
          (check
           (check-page))
          (t
           (write-text *page* (make-page))
           0))))

(run-driver #'main
            :about "Writes docs/library.md from the sources."
            :options '(("--check" :flag nil "change nothing and compare")))
