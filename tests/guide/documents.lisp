;;;; Reading the documents, the table of listings and the listings themselves.

(in-package :run-guide)

(defparameter *item*
  "\\A(?:(?:type|reactor|unit|frame|interrupt|var|reserve)\\s+(\\w+)|(\\w+)(?:\\(|:| at ))")

(defstruct block-of
  "A block between fences, with the number of its first line."
  document
  number
  text)

(defun read-blocks (document)
  (let ((lines (coerce (split-text (read-text (project-path "docs" document))
                                   (string #\Newline))
                       'vector))
        (start nil))
    (loop for line across lines
          for number from 1
          when (starts-with "```" line)
            if start
              collect (make-block-of
                       :document document
                       :number start
                       :text (join-lines (coerce (subseq lines (1- start) (1- number)) 'list)))
              and do (setf start nil)
            else
              do (setf start (1+ number)))))

(defun join-lines (lines)
  (join-texts lines (string #\Newline)))

(defun split-all-lines (text)
  (split-text text (string #\Newline)))

(defun trim-line-ends (text)
  (string-trim '(#\Newline) text))

(defun is-blank (line)
  (string= "" (string-trim '(#\Space #\Tab #\Return) line)))

(defun key-of (text)
  "The first line. Several listings begin with the type Speed, so there the next line follows it."
  (let* ((lines (loop for line in (split-all-lines text)
                      unless (is-blank line)
                        collect (string-trim " " (cut-text (replace-matches "\\s+" line " ") 60))))
         (is-shared (and (rest lines) (starts-with "type Speed: " (first lines)))))
    (cond (is-shared (format nil "~A then ~A" (first lines) (second lines)))
          (lines (first lines))
          (t ""))))

(defun read-settings (text)
  "The words name=value of a row of the table, as a list of pairs."
  (loop for (nil name value) in (find-matches "(\\w+)=(\"[^\"]*\"|\\S+)" text)
        collect (cons name (string-trim "\"" value))))

(defun read-table (path)
  "Each row of listings.txt, as the key of a listing and how it is built."
  (loop for line in (split-all-lines (read-text path))
        unless (or (is-blank line) (starts-with "#" line))
          collect (let ((place (search " || " line)))
                    (cons (subseq line 0 place)
                          (read-settings (subseq line (+ place 4)))))))

(defun find-setting (how name)
  (rest (assoc name how :test #'string=)))

(defun opens-item (line)
  (and (plusp (length line))
       (not (find (char line 0) '(#\Space #\Tab #\} #\] #\) #\@ #\")))))

(defun split-parts (text)
  "The text cut where a new item starts at the left margin."
  (let ((parts nil)
        (now nil))
    (dolist (line (split-all-lines text))
      (when (and (opens-item line)
                 now
                 (not (starts-with "@" (first now)))
                 (not (starts-with "\"\"\"" (first now))))
        (push (trim-line-ends (join-lines (reverse now))) parts)
        (setf now nil))

      (push line now))

    (push (trim-line-ends (join-lines (reverse now))) parts)

    (nreverse parts)))

(defun list-items (text)
  "The named items of a listing, each as its name and its text. The first of a name counts."
  (let ((items nil))
    (dolist (part (split-parts text))
      (let* ((bare (replace-matches "(?s)\\A@\\w+ \"\"\".*?\"\"\"\\n" part ""))
             (match (find-match *item* bare))
             (name (and match (or (second match) (third match)))))
        (when (and name (not (assoc name items :test #'string=)))
          (push (cons name part) items))))

    (nreverse items)))

(defun split-modules (text)
  "The modules of a listing with their lines, and the text that stands in none."
  (let ((modules nil)
        (others nil)
        (now nil)
        (docs nil))
    (dolist (line (split-all-lines text))
      (let ((opens (find-match "\\Amodule ([A-Za-z0-9:]+) \\{" line)))
        (cond ((and (not now) opens)
               (setf now (list (second opens)))
               (setf (rest now) (append docs (list line)))
               (setf docs nil))
              (now
               (setf (rest now) (append (rest now) (list line)))
               (when (string= line "}")
                 (push now modules)
                 (setf now nil)))
              ((or (starts-with "@" line)
                   (starts-with "\"\"\"" line)
                   (and docs (< (count "\"\"\"" docs :test #'string=) 2)))
               (setf docs (append docs (list line))))
              (t
               (setf others (append others docs (list line)))
               (setf docs nil)))))

    (when now
      (push now modules))

    (values (nreverse modules)
            (trim-line-ends (join-lines (append others docs))))))

(defun name-module-file (name)
  "Boards::FeatherF405 stands in boards/feather_f405.ves."
  (format nil "~{~A~^/~}.ves"
          (loop for part in (split-text name "::")
                collect (string-downcase
                         (replace-matches "(?<=[a-z0-9])([A-Z])"
                                          part
                                          (lambda (match)
                                            (format nil "_~A" (second match))))))))
