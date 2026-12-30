;;;; Checks the folds and indents of each editor against files that ves fmt has laid out.

(defpackage :ves-editors/check-lines
  (:use :cl :ves-base
        :ves-editors/code-views :ves-editors/trees :ves-editors/queries :ves-editors/folding
        :ves-editors/neovim :ves-editors/vscode :ves-editors/bench)
  (:export #:check-folds #:check-indents #:check-begun #:check-code
           #:compare-folds #:map-emptied #:name-line))

(in-package :ves-editors/check-lines)

(defparameter *emptied-lines* 3 "How many lines of each file are emptied, one at a time.")

(defun name-line (source number)
  (format nil "~A:~D" (source-name source) (1+ number)))

(defun has-lines-inside (lines fold)
  "Whether a fold hides anything."
  (loop for number from (1+ (car fold)) below (cdr fold)
        thereis (not (is-blank (svref lines number)))))

(defun has-fold (folds fold)
  "Whether an editor folds these lines. It may leave the last one in sight."
  (or (member fold folds :test #'equal)
      (member (cons (car fold) (1- (cdr fold))) folds :test #'equal)))

(defun list-wanted-folds (view rows has-documentation)
  (append (list-brace-folds view rows)
          (and has-documentation (list-documentation-folds view rows))))

(defun compare-folds (name bench sources read-folds &key has-documentation)
  "read-folds: gives the first and last line of each fold that an editor offers in a source."
  (let ((count 0)
        (wrong '()))
    (map-source-views
     (lambda (source view)
       (let ((lines (list-lines source))
             (given (funcall read-folds source)))
         (dolist (fold (list-wanted-folds view (make-rows (view-text view)) has-documentation))
           (when (has-lines-inside lines fold)
             (incf count)

             (unless (has-fold given fold)
               (push (format nil "~A ~A" (name-line source (car fold))
                             (string-trim " " (svref lines (car fold))))
                     wrong))))))
     bench
     sources)

    (make-finding :name name
                  :is-failing (or (> (length wrong) (floor count 1000)) (zerop count))
                  :facts (format nil "~D in ~D files, ~D missing"
                                 count (length sources) (length wrong))
                  :examples (reverse wrong))))

(defun is-inside (folds number)
  "Whether a line stands behind the first line of a doc and belongs to it."
  (some (lambda (fold) (< (car fold) number (1+ (cdr fold)))) folds))

(defun compare-indents (name bench share read-file)
  "share: how many of the lines may differ. read-file: gives a function from the lines of a source
and a number to the indent of that line, or to NIL where the line keeps its own."
  (let ((count 0)
        (wrong '())
        (sources (list-formatted-sources bench)))
    (map-source-views
     (lambda (source view)
       (let ((lines (list-lines source))
             (find-given (funcall read-file source))
             (docs (list-documentation-folds view (make-rows (view-text view)))))
         (loop for line across lines
               for number from 0
               unless (or (is-blank line) (is-inside docs number))
                 do (let ((given (funcall find-given lines number)))
                      (incf count)

                      (unless (member given (list nil (find-indent line)))
                        (push (format nil "~A ~D wanted, ~D given: ~A" (name-line source number)
                                      (find-indent line) given (string-trim " " line))
                              wrong))))))
     bench
     sources)

    (make-finding :name name
                  :is-failing (or (> (length wrong) (* count share)) (zerop count))
                  :facts (format nil "~D lines in ~D files, ~D differ"
                                 count (length sources) (length wrong))
                  :examples (reverse wrong))))

(defun join-lines (lines)
  (join-texts (coerce lines 'list) (string #\Newline)))

(defun empty-line (lines number)
  "The text of the lines with nothing on one of them."
  (let ((changed (copy-seq lines)))
    (setf (svref changed number) "")
    (join-lines changed)))

(defun map-emptied (function bench)
  "Calls the function with a source, the number of a line, and the text with that line emptied."
  (let ((chance (make-chance (bench-seed bench))))
    (map-source-views
     (lambda (source view)
       (let ((lines (list-lines source))
             (docs (list-documentation-folds view (make-rows (view-text view)))))
         (loop repeat *emptied-lines*
               for number = (choose-line lines chance docs)
               while number
               do (funcall function source number (empty-line lines number)))))
     bench
     (list-formatted-sources bench))))

(defun check-folds (bench)
  (with-parser (parser (bench-parser-program bench))
    (open-query parser "folds.scm")

    (compare-folds "folds by the query"
                   bench
                   (list-formatted-sources bench)
                   (lambda (source)
                     (let ((rows (make-rows (source-text source))))
                       (loop for capture in (list-captures parser (source-text source))
                             collect (cons (find-row rows (capture-start capture))
                                           (find-row rows (capture-end capture))))))
                   :has-documentation t)))

(defun check-indents (bench)
  (with-parser (parser (bench-parser-program bench))
    (let ((settings (list-indent-settings (open-query parser "indents.scm"))))
      (compare-indents "indents by the query"
                       bench
                       0
                       (lambda (source)
                         (let ((indented (read-indented parser settings (source-text source))))
                           (lambda (lines number)
                             (declare (ignore lines))

                             (find-query-indent indented number))))))))

(defun check-begun (bench)
  "The indent that Neovim gives an empty line, where a formatted one stood."
  (let ((count 0)
        (wrong '()))
    (with-parser (parser (bench-parser-program bench))
      (let ((settings (list-indent-settings (open-query parser "indents.scm"))))
        (map-emptied
         (lambda (source number text)
           (let* ((line (svref (list-lines source) number))
                  (indented (read-indented parser settings (encode-text text)))
                  (given (find-query-indent indented number)))
             (incf count)

             (unless (member given (list nil (find-indent line)))
               (push (format nil "~A ~D wanted, ~D given: ~A" (name-line source number)
                             (find-indent line) given (string-trim " " line))
                     wrong))))
         bench)))

    (make-finding :name "begun by the query"
                  :is-failing (or (> (length wrong) (floor count 100)) (zerop count))
                  :facts (format nil "~D emptied lines, ~D differ" count (length wrong))
                  :examples (reverse wrong))))

(defun check-code (bench)
  "Folds and indents by the settings of VS Code, which see one line at a time."
  (let ((rules (read-rules (project-path "editors/vscode/language-configuration.json"))))
    (list (compare-folds "folds in VS Code"
                         bench
                         (list-formatted-sources bench)
                         (lambda (source)
                           (list-rule-folds rules (list-lines source)))
                         :has-documentation t)
          (compare-indents "indents in VS Code"
                           bench
                           1/200
                           (lambda (source)
                             (declare (ignore source))

                             (lambda (lines number)
                               (find-rule-indent rules lines number)))))))
