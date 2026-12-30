;;;; What the formatted texts have to be.

(in-package :run-format)

(defun print-count (title good all)
  (print-line "~52A ~D of ~D" title good all))

(defun show-difference (work wanted found)
  "The first lines in which the two texts differ."
  (let ((one (join-path work "wanted.txt"))
        (other (join-path work "found.txt")))
    (write-text one wanted)
    (write-text other found)

    (let ((lines (split-lines (describe-diff one other))))
      (dolist (line (subseq lines 0 (min 12 (length lines))))
        (print-line "    ~A" line)))))

(defun compare-texts (work title wanted found)
  "Whether the table found holds each text of the list wanted. An empty list fails."
  (let ((bad (loop for (name . text) in wanted
                   unless (equal text (gethash name found))
                     collect (cons name text))))
    (print-count title (- (length wanted) (length bad)) (length wanted))

    (loop for (name . text) in bad
          repeat 5
          do (print-line "  ~A" name)
             (show-difference work text (or (gethash name found) "")))

    (and wanted (not bad))))

(defun count-words (text)
  "How often each word or mark stands in the text, without those of the layout."
  (let ((layout (list "(" ")" "," "{" "}" "->" "ret" (string #\Newline) "none" "for" "in" "each"
                      "map" "reduce" "collect" "[" "]"))
        (counts (make-hash-table :test 'equal)))
    (dolist (token (list-token-texts text))
      (dolist (part (if (string= token ">>") '(">" ">") (list token)))
        (unless (member part layout :test #'string=)
          (incf (gethash (join-texts (split-words part) " ") counts 0)))))

    counts))

(defun count-typed-totals (text)
  "The number of for with reduce, which writes the type of its total."
  (loop for (one other) on (list-token-texts text)
        count (and other (string= one "reduce") (string/= other "("))))

(defun find-gained (before after)
  "The words that after holds more often or less often than before, with the difference."
  (let ((counts (count-words after)))
    (loop for word being the hash-keys of (count-words before) using (hash-value count)
          do (decf (gethash word counts 0) count))

    (loop for word being the hash-keys of counts using (hash-value count)
          unless (zerop count)
            collect (cons word count))))

(defun judge-words (before after)
  "NIL, or the words that differ by more than the types of the totals."
  (let* ((gained (- (count-typed-totals after) (count-typed-totals before)))
         (extra (find-gained before after))
         (marks (list ":" "="))
         (is-same (every (lambda (mark)
                           (= gained (or (cdr (assoc mark extra :test #'string=)) 0)))
                         marks))
         (others (remove-if (lambda (one) (member (car one) marks :test #'string=)) extra)))
    (unless (and is-same
                 (every (lambda (one) (plusp (* (cdr one) gained))) others))
      (or others extra (list :totals)))))

(defun compare-words (texts formatted)
  "A for with reduce writes the type of its total, and the call reduce does not."
  (let ((bad (loop for (name . text) in formatted
                   for extra = (judge-words (cdr (assoc name texts :test #'string=)) text)
                   when extra
                     collect (cons name extra))))
    (print-count "the same words and marks" (- (length formatted) (length bad)) (length formatted))

    (loop for (name . extra) in bad
          repeat 8
          do (print-line "   ~A ~S" name (subseq extra 0 (min 8 (length extra)))))

    (and formatted (not bad))))

(defun is-one-literal (line)
  (some (lambda (token) (> (length token) 60)) (list-token-texts line)))

(defun count-quotes (line)
  (length (find-matches "\"\"\"" line)))

(defun judge-line (line number lines is-in-doc)
  "What is wrong with the line at this number of the vector."
  (let ((wrong nil))
    (when (string/= line (string-right-trim '(#\Space #\Tab #\Return) line))
      (push "a space at the end" wrong))

    (when (and (> (length line) 100) (not is-in-doc) (not (is-one-literal line)))
      (push (format nil "~D columns" (length line)) wrong))

    (when (and (not is-in-doc)
               (> number 1)
               (string= line "")
               (string= (aref lines (- number 2)) "")
               (< number (length lines)))
      (push "two blank lines" wrong))

    (reverse wrong)))

(defun list-line-faults (name text)
  (let ((lines (coerce (split-text text (string #\Newline)) 'vector))
        (faults nil)
        (is-in-doc nil))
    (loop for line across lines
          for number from 1
          do (dolist (wrong (judge-line line number lines is-in-doc))
               (push (list name number wrong) faults))

             (when (= 1 (count-quotes line))
               (setf is-in-doc (not is-in-doc))))

    (when (and (string/= text "")
               (or (not (ends-with (string #\Newline) text))
                   (ends-with (format nil "~%~%") text)))
      (push (list name (length lines) "the end of the file") faults))

    (reverse faults)))

(defun check-lines (formatted)
  (let ((faults (loop for (name . text) in formatted
                      append (list-line-faults name text))))
    (print-line "~52A ~D problems" "lines of 100 columns, clean ends" (length faults))

    (loop for (name number wrong) in faults
          repeat 10
          do (print-line "  ~A:~D ~A" name number wrong))

    (and formatted (not faults))))

(defun time-mode (runner listing)
  "The seconds that one run over the list takes."
  (let ((start (get-internal-real-time)))
    (run-mode runner "q" listing)

    (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0)))

(defun measure-speed (runner texts)
  (let ((source (remove-if-not (lambda (one)
                                 (or (starts-with "ves/" (car one))
                                     (starts-with "tools/" (car one))))
                               texts)))
    (run-formatter runner "q" source "speed")

    (let ((best (loop with listing = (join-path (runner-folder runner) "speed/list.txt")
                      repeat 5
                      minimize (time-mode runner listing)))
          (size (reduce #'+ source :key (lambda (one) (length (cdr one))))))
      (print-line "~52A ~,3F s for ~D files, ~D bytes"
                  "reading and formatting src" best (length source) size)

      (and source (< best 1.0)))))

(defun list-expected (formatted)
  "The written cases that stand in expected/, each with its wanted text."
  (loop for (name) in formatted
        for path = (join-path *here* "expected" (base-name name))
        when (and (starts-with "cases/" name) (is-file path))
          collect (cons name (read-text path))))

(defun check-narrowing (runner work texts)
  (let ((wanted (read-text (join-path *here* "expected/narrowed_calls.after_checking.ves")))
        (text (cdr (assoc "cases/narrowed_calls.ves" texts :test #'string=))))
    (compare-texts work
                   "wrap and clamp become operators when allowed"
                   (list (cons "narrowed_calls.ves" wanted))
                   (run-formatter runner "n" (list (cons "narrowed_calls.ves" text)) "narrowed"))))
