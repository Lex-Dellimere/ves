;;;; Reads the word list of the compiler and sorts its words by the place where each has a meaning.

(defpackage :ves-editors/tables
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:read-tables #:find-place
           #:tables-reserved #:tables-types #:tables-functions #:tables-suffixes
           #:tables-edges #:tables-places))

(in-package :ves-editors/tables)

(defparameter *places*
  '(("declaration" "unit" "frame")
    ("loop" "reduce")
    ("wait" "within" "cycles")
    ("trigger" "start" "half" "full")
    ("field" "at" "byte" "bit" "width" "read" "write" "acknowledge" "consume" "after" "big" "little"
     "length" "checksum" "from")
    ("journal" "version" "migrate" "from" "old")
    ("assembly" "touches" "memory")
    ("library" "c"))
  "The words that have a meaning in one place only, by section 2.2 of the reference.")

(defparameter *members*
  '("low" "high" "size" "view" "append" "shorten" "clear" "get" "give" "recover" "commit")
  "Library functions that are always called behind the name of a type or a module.")

(defparameter *edges* '("rising" "falling" "both" "drop" "latest" "fault" "before_dram"))

(defstruct tables
  reserved types functions suffixes edges places)

(defun find-place (tables place)
  "The words of one place, such as field."
  (rest (assoc place (tables-places tables) :test #'string=)))

(defun list-between (words first last)
  "The words from the first one to the last one, with both."
  (subseq words
          (position first words :test #'string=)
          (1+ (position last words :test #'string=))))

(defun read-words (source)
  (split-words (join-texts (mapcar #'second
                                   (find-matches "known_\\d+: text = \"([^\"]*)\"" source)))))

(defun count-reserved (source)
  (parse-integer (second (find-match "last_keyword: u32 = (\\d+)" source))))

(defun list-functions (words)
  (append (set-difference-in-order (list-between words "wrap" "commit") *members*)
          '("length" "reduce")))

(defun set-difference-in-order (words others)
  (remove-if (lambda (word) (member word others :test #'string=)) words))

(defun check-known (listed words)
  "Stops when the compiler lacks a word that an editor would colour."
  (let ((missing (set-difference-in-order listed words)))
    (when missing
      (error "the compiler has no word ~A" (join-texts missing " ")))))

(defun read-tables ()
  (let* ((source (read-text (project-path "ves/source/words.ves")))
         (words (read-words source)))
    (mapc (lambda (listed) (check-known listed words))
          (cons *edges* (mapcar #'rest *places*)))

    (make-tables :reserved (subseq words 0 (count-reserved source))
                 :types (list-between words "u8" "vector3")
                 :functions (list-functions words)
                 :suffixes (list-between words "s" "uJ")
                 :edges *edges*
                 :places *places*)))
