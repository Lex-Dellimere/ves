;;;; Checks the grammar against the compiler's parser.

(defpackage :ves-editors/check-parsing
  (:use :cl :ves-base :ves-base/json
        :ves-editors/parser-program :ves-editors/code-views :ves-editors/trees
        :ves-editors/word-classes :ves-editors/shapes :ves-editors/damage
        :ves-editors/differences :ves-editors/bench)
  (:export #:check-files #:check-differences #:check-mutations #:check-names #:check-shapes))

(in-package :ves-editors/check-parsing)

(defparameter *mutation-count* 6000)

(defun describe-mistake (mistake)
  (if mistake
      (format nil "V~4,'0D at letter ~D"
              (mistake-code mistake) (mistake-place mistake))
      "none"))

(defun describe-verdicts (mistake error)
  (format nil "compiler ~A, grammar ~A" (describe-mistake mistake) (or error "none")))

(defun judge-file (source error)
  "Says :same, :known or :wrong. error: the first one of the grammar, or NIL."
  (let ((is-refused (and (source-mistake source) t))
        (has-error (and error t)))
    (cond ((is-refused-file (source-name source))
           (if (and is-refused (not has-error)) :known :wrong))
          ((eq is-refused has-error) :same)
          (t :wrong))))

(defun check-files (bench)
  (let ((known 0)
        (wrong '()))
    (with-parser (parser (bench-parser-program bench))
      (dolist (source (bench-sources bench))
        (let ((error (find-first-error parser (source-text source))))
          (ecase (judge-file source error)
            (:same nil)
            (:known (incf known))
            (:wrong (push (format nil "~A ~A" (source-name source)
                                  (describe-verdicts (source-mistake source) error))
                          wrong))))))

    (make-finding :name "files"
                  :is-failing (or wrong (null (bench-sources bench)))
                  :facts (format nil "~D files and blocks, the compiler refuses ~D, ~
                                      ~D known differences, ~D others"
                                 (length (bench-sources bench))
                                 (count-if #'source-mistake (bench-sources bench))
                                 known
                                 (length wrong))
                  :examples (reverse wrong))))

(defun judge-example (parser example mistake)
  "What is wrong when the parser or the grammar does not do what the example says, or NIL."
  (let ((error (find-first-error parser (encode-text (example-text example)))))
    (unless (and (eq (null mistake) (example-parser-takes example))
                 (eq (null error) (example-grammar-takes example)))
      (format nil "~A: ~A" (example-name example) (describe-verdicts mistake error)))))

(defun check-differences (bench)
  (let* ((examples (list-examples))
         (mistakes (list-verdicts bench (mapcar #'example-text examples)))
         (wrong (with-parser (parser (bench-parser-program bench))
                  (loop for example in examples
                        for mistake in mistakes
                        for fault = (judge-example parser example mistake)
                        when fault
                          collect fault))))
    (make-finding :name "known differences"
                  :is-failing wrong
                  :facts (format nil "~D examples" (length examples))
                  :examples wrong)))

(defun list-spare-words (texts)
  "The words of the texts, each once, with twenty ends of lines so that these come often."
  (let ((words (make-hash-table :test 'equal)))
    (dolist (text texts)
      (dolist (part (list-parts text))
        (when (string/= "" (string-trim '(#\Space #\Tab #\Newline) part))
          (setf (gethash part words) t))))

    (append (sort (loop for word being the hash-keys of words collect word) #'string<)
            (make-list 20 :initial-element (string #\Newline)))))

(defun list-changed-lines (before after)
  "The lines of the second text that the first one does not have."
  (let ((old (make-hash-table :test 'equal)))
    (dolist (line (split-text before (string #\Newline)))
      (setf (gethash line old) t))

    (remove-if (lambda (line) (gethash line old))
               (split-text after (string #\Newline)))))

(defun judge-mutation (parser before after mistake)
  "Says :same or :known, or gives a line on a difference that has no reason yet."
  (let ((error (find-first-error parser (encode-text after))))
    (if (eq (null error) (null mistake))
        :same
        (let ((changed (list-changed-lines before after)))
          (if (is-known-difference after changed
                                   :code (and mistake (mistake-code mistake))
                                   :place (and error (parse-integer error :junk-allowed t)))
              :known
              (format nil "~A: ~A" (describe-verdicts mistake error)
                      (join-texts changed " | ")))))))

(defun check-mutations (bench)
  (with-parser (parser (bench-parser-program bench))
    (let* ((chance (make-chance (bench-seed bench)))
           (texts (coerce (remove-if-not (lambda (text) (< (length text) 2500))
                                         (list-small-texts bench parser))
                          'vector))
           (spare (coerce (list-spare-words (coerce texts 'list)) 'vector))
           (first (loop repeat *mutation-count* collect (choose chance texts)))
           (changed (loop for text in first collect (mutate text chance spare)))
           (verdicts (loop for before in first
                           for after in changed
                           for mistake in (list-verdicts bench changed)
                           collect (judge-mutation parser before after mistake)))
           (wrong (remove-if #'keywordp verdicts)))
      (make-finding :name "changed files"
                    :is-failing wrong
                    :facts (format nil "~D changed files, ~D known differences, ~D others"
                                   (length changed) (count :known verdicts) (length wrong))
                    :examples wrong))))

(defun list-place-words (word-list)
  "The words that have a meaning in one place only."
  (append (loop for words being the hash-values of (gethash "places" word-list)
                append (coerce words 'list))
          (coerce (gethash "edges" word-list) 'list)
          (coerce (gethash "functions" word-list) 'list)))

(defun list-claim-words (bench)
  (let ((words '()))
    (map-source-views (lambda (source view)
                        (declare (ignore source))

                        (loop for node across (view-nodes view)
                              when (string= (code-node-kind node) "ClaimNode")
                                do (pushnew (read-token view (code-node-token node)) words
                                            :test #'string=)))
                      bench
                      (list-good-sources bench))

    words))

(defun list-free-words (bench)
  "The words with a meaning in some place that are no reserved words and no types."
  (let ((word-list (make-word-list)))
    (sort (remove-duplicates
           (remove-if (lambda (word)
                        (or (word-list-has word-list "reserved" word)
                            (word-list-has word-list "types" word)))
                      (append (list-place-words word-list) (list-claim-words bench)))
           :test #'string=)
          #'string<)))

(defun check-names (bench)
  (let* ((template (read-text (find-grammar-file "check/names.txt")))
         (words (list-free-words bench))
         (texts (loop for word in words collect (replace-text template "NAME" word)))
         (wrong (with-parser (parser (bench-parser-program bench))
                  (loop for word in words
                        for text in texts
                        for mistake in (list-verdicts bench texts)
                        for error = (find-first-error parser (encode-text text))
                        when (or mistake error)
                          collect (format nil "~A: ~A" word
                                          (describe-verdicts mistake error))))))
    (make-finding :name "words as names"
                  :is-failing wrong
                  :facts (format nil "~D words of one place stand as names everywhere else, ~
                                      ~D don't"
                                 (length words) (length wrong))
                  :examples wrong)))

(defun check-shapes (bench)
  (let ((word-list (make-word-list))
        (count 0)
        (wrong '()))
    (with-parser (parser (bench-parser-program bench))
      (map-source-views
       (lambda (source view)
         (multiple-value-bind (compared missing)
             (compare-shapes view (read-tree parser (source-text source)) word-list)
           (incf count compared)

           (loop for (place . kind) in missing
                 do (push (format nil "~A ~A at letter ~D" (source-name source) kind place)
                          wrong))))
       bench
       (list-good-sources bench)))

    (make-finding :name "shape of the tree"
                  :is-failing wrong
                  :facts (format nil "~D nodes, ~D differ" count (length wrong))
                  :examples (reverse wrong))))
