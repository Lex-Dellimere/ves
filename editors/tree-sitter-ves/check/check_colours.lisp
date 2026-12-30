;;;; Checks the colour that each editor gives a word against the class the compiler's tree gives it.

(defpackage :ves-editors/check-colours
  (:use :cl :ves-base
        :ves-editors/parser-program :ves-editors/code-views :ves-editors/trees
        :ves-editors/word-classes :ves-editors/queries :ves-editors/scopes :ves-editors/fits
        :ves-editors/bench)
  (:export #:check-highlights #:check-textmate #:compare-faces))

(in-package :ves-editors/check-colours)

(defparameter *coloured-kinds* '("Word" "Number" "Decimal" "Quantity")
  "TextMate and Emacs are compared on these alone, since marks have no face of their own.")

(defstruct comparison
  "Words that were compared, and for each pair of classes that differ how often and where first."
  (count 0) (wrong (make-hash-table :test 'equal)))

(defun note-difference (comparison source class given place)
  (let* ((key (format nil "~A stands as ~A" class given))
         (entry (gethash key (comparison-wrong comparison))))
    (if entry
        (incf (car entry))
        (setf (gethash key (comparison-wrong comparison))
              (cons 1 (format nil "~A at letter ~D" (source-name source) place))))))

(defun is-compared (sheet view place kinds)
  "Whether the word at a place has a class. The word behind an @ belongs to it."
  (let ((kind (token-kind (svref (view-tokens view) place))))
    (and (not (starts-with "EndOf" kind))
         (or (null kinds) (member kind kinds :test #'string=))
         (find-class-of sheet place)
         (not (and (plusp place) (string= (word-at sheet (1- place)) "@"))))))

(defun compare-file (comparison source view find-given fits word-list kinds)
  (let ((sheet (read-sheet view word-list)))
    (loop for token across (view-tokens view)
          for place from 0
          when (is-compared sheet view place kinds)
            do (let ((class (find-class-of sheet place))
                     (given (funcall find-given (token-start token))))
                 (incf (comparison-count comparison))

                 (unless (funcall fits class given)
                   (note-difference comparison source class given (token-start token)))))))

(defun list-differences (comparison)
  "A line for each pair of classes, the most frequent first."
  (let ((rows (loop for key being the hash-keys of (comparison-wrong comparison)
                      using (hash-value entry)
                    collect (list (car entry) key (cdr entry)))))
    (loop for (times key example) in (stable-sort rows #'> :key #'first)
          collect (format nil "~D ~A, ~A" times key example))))

(defun count-differences (comparison)
  (loop for entry being the hash-values of (comparison-wrong comparison)
        sum (car entry)))

(defun compare-classes (name bench sources read-file fits &optional kinds)
  "read-file: gets a source and gives a function from the place of a word to what an editor gives
it. fits: says whether that stands for a class. kinds: of the words to compare, or NIL for all."
  (let ((comparison (make-comparison))
        (word-list (make-word-list)))
    (map-source-views (lambda (source view)
                        (compare-file comparison source view (funcall read-file source)
                                      fits word-list kinds))
                      bench
                      sources)

    (make-finding :name name
                  :is-failing (or (list-differences comparison)
                                  (zerop (comparison-count comparison)))
                  :facts (format nil "~D words in ~D files, ~D differ"
                                 (comparison-count comparison)
                                 (length sources)
                                 (count-differences comparison))
                  :examples (list-differences comparison))))

(defun read-highlights (parser conditions source)
  "The names that the query gives each word, by its place."
  (let ((given (make-hash-table))
        (text (source-text source)))
    (dolist (capture (list-captures parser text))
      (let ((word (decode-text (subseq text (capture-start capture) (capture-end capture)))))
        (when (funcall (svref conditions (capture-pattern capture)) word)
          (pushnew (capture-name capture) (gethash (capture-start capture) given)
                   :test #'string=))))

    given))

(defun check-highlights (bench)
  (with-parser (parser (bench-parser-program bench))
    (let ((conditions (list-word-conditions (open-query parser "highlights.scm"))))
      (compare-classes "highlights"
                       bench
                       (list-good-sources bench)
                       (lambda (source)
                         (let ((given (read-highlights parser conditions source)))
                           (lambda (place)
                             (sort (copy-list (gethash place given)) #'string<))))
                       (lambda (class names)
                         (equal names (list class)))))))

(defun check-textmate (bench)
  (let ((grammar (read-grammar (project-path "editors/vscode/syntaxes/ves.tmLanguage.json"))))
    (compare-classes "TextMate"
                     bench
                     (list-sample bench)
                     (lambda (source)
                       (let ((scopes (list-scopes grammar (decode-text (source-text source)))))
                         (lambda (place)
                           (join-texts (remove-if (lambda (scope) (starts-with "meta." scope))
                                                  (svref scopes place))
                                       " "))))
                     #'fits-scope
                     *coloured-kinds*)))

(defun compare-faces (bench sources find-faces)
  "find-faces: gives the faces of a source by the places of its words."
  (compare-classes "faces in Emacs"
                   bench
                   sources
                   (lambda (source)
                     (let ((faces (funcall find-faces source)))
                       (lambda (place)
                         (gethash place faces))))
                   #'fits-face
                   *coloured-kinds*))
