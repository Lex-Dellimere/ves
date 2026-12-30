;;;; Reads the instruction tables of the processors and writes instructions for each line.

(in-package :ves-assembly)

(defparameter *places*
  (split-words "atb8 atb11 atb20 atb24 atbranch atjump atb26 atb19 atb14 atadr atpool atcall
    short far farchoice"))

(defstruct table
  names
  lines)

(defun read-table-text (setup)
  "The sources of the tables, with each call on one line."
  (let ((text (join-texts (loop for name in (setup-tables setup)
                                collect (read-text (project-path "ves/assembly/processors" name))))))
    (dolist (name (setup-without setup))
      (setf text (replace-matches
                  (format nil "(?s)\\n    ~A\\(change work.*?\\n    \\}\\n" name)
                  text
                  (format nil "~%"))))

    (setf text (replace-matches "\\(\\s*work,\\s*" text "(work, "))
    (setf text (replace-matches "(\"|\\d),\\s*(\"|\\d)" text
                                (lambda (parts)
                                  (format nil "~A, ~A" (second parts) (third parts)))))

    (replace-matches "Table::long_line\\(work, \"([^\"]*)\", \"([^\"]*)\",?\\s*\\)" text
                     (lambda (parts)
                       (format nil "Table::line(work, \"~A == ~A\")"
                               (second parts) (third parts))))))

(defun parse-number-word (word)
  "A number as Ves writes it, decimal or with 0x, 0b or 0o."
  (let* ((is-negative (starts-with "-" word))
         (body (if is-negative (subseq word 1) word))
         (radix (cond ((starts-with "0x" body) 16)
                      ((starts-with "0b" body) 2)
                      ((starts-with "0o" body) 8)
                      (t 10)))
         (size (parse-integer (remove #\_ (if (= radix 10) body (subseq body 2))) :radix radix)))
    (if is-negative (- size) size)))

(defun add-names (names key pairs)
  "names: a table of lists of pairs of a word and its number."
  (setf (gethash key names) (append (gethash key names) pairs)))

(defun read-names (text)
  (let ((names (make-hash-table :test 'equal)))
    (loop for (nil name line) in (find-matches
                                  "Table::names\\(work, \"([^\"]*)\", \"([^\"]*)\",?\\s*\\)" text)
          do (add-names names name
                        (loop for (word number) on (split-words line) by #'cddr
                              when number
                                collect (cons word (parse-number-word number)))))

    (loop for (nil name letters first-number last-number)
            in (find-matches
                (format nil "Table::numbered\\(work, \"([^\"]*)\", \"([^\"]*)\", ~
                             (\\d+), (\\d+),?\\s*\\)")
                text)
          do (add-names names name
                        (loop for number from (parse-integer first-number)
                                to (parse-integer last-number)
                              collect (cons (format nil "~A~D" letters number) number))))

    names))

(defun check-line-width (kind line)
  "The bits of a line of a table have to fill whole instructions."
  (let* ((encoding (second (split-text line " == ")))
         (bits (remove #\Space (first (find-match "\\A[a-z01 ]+" encoding))))
         (width (if (starts-with "thumb" kind) 16 32)))
    (unless (zerop (mod (length bits) width))
      (give-up "~D bits in ~A" (length bits) line))))

(defun read-table (kind setup)
  (let* ((text (read-table-text setup))
         (names (read-names text))
         (lines (mapcar #'second (find-matches
                                  "Table::line\\(\\s*work, \"([^\"]*)\",?\\s*\\)" text))))
    (unless (string= kind "x86")
      (dolist (line lines)
        (check-line-width kind line)))

    (make-table :names names :lines lines)))

(defun find-names (table key)
  (gethash key (table-names table)))
