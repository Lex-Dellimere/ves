;;;; ves show layout: where each field of a record, a choice and a layout lies.

(defpackage :layout-checks
  (:use :cl :ves-base :ves-base/patterns :checks :shown)
  (:export #:*layout-checks*))

(in-package :layout-checks)

(defparameter *layout-checks*
  '(gives-each-field-and-its-padding lists-each-record-without-a-hole
    keeps-a-long-place-apart-from-the-size reads-each-field-where-it-lies
    gives-the-size-of-the-report places-the-bits-without-a-name names-the-type-in-a-generic-case
    says-that-there-is-no-type names-layout-in-the-help gives-a-smaller-order
    keeps-its-word-on-the-order-of-reading keeps-its-word-on-the-order-of-loose
    gives-no-order-where-it-has-to-stay gives-the-frames-of-a-transform))

(defparameter *header* '(1 2 3 4 5 6 7 8 9 10 11 12)
  "The bytes that the program reads as a header.")

(defun gives-each-field-and-its-padding ()
  (check-expected "scale" (show "layout" "layout" "--function" "scale")))

(defun keeps-a-long-place-apart-from-the-size ()
  (check-line "^    at 34304 4   bytes  count: u32$"
              (show "layout" "layout" "--function" "count_letters")))

;;; Records without a hole

(defstruct part
  place
  size
  is-lost)

(defun list-parts (record)
  (loop for (nil place size what)
          in (find-matches "(?m)^    at (\\d+) +(\\d+) +bytes? +(.*)$" record)
        collect (make-part :place (parse-integer place)
                           :size (parse-integer size)
                           :is-lost (starts-with "nothing" what))))

(defun check-record (record size)
  "Each part starts where the last one ends, and the lost bytes are as many as it says."
  (let ((parts (list-parts record))
        (told (first (find-numbers "^    Room that holds nothing: (\\d+) bytes?\\.$" record)))
        (end 0))
    (dolist (part parts)
      (check-same "the place of a part" (part-place part) end)
      (incf end (part-size part)))

    (check-same "the size of a record" end size)
    (check-same "the bytes that hold nothing"
                (reduce #'+ (remove-if-not #'part-is-lost parts) :key #'part-size)
                (or told 0))))

(defun lists-each-record-without-a-hole ()
  (let ((count 0))
    (dolist (paragraph (split-text (show "layout" "layout" "--function" "scale")
                                   (format nil "~%~%")))
      (let ((size (first (find-numbers "\\A\\S.*, an? (?:record|tuple) of (\\d+) bytes?"
                                       paragraph))))
        (when size
          (incf count)
          (check-record paragraph size))))

    (check-that "there are two records or more" (>= count 2))))

;;; Bits against the program

(defun read-bits (byte bit width is-big)
  "The number that lies there in the header."
  (let* ((size (ceiling (+ bit width) 8))
         (bytes (subseq *header* byte (+ byte size)))
         (whole (reduce (lambda (sum next) (+ (* 256 sum) next))
                        (if is-big bytes (reverse bytes)))))
    (ldb (byte width bit) whole)))

(defun list-shown-fields (text)
  "Pairs of a name and the number that its position gives."
  (loop for (nil byte bit width name type)
          in (find-matches
              "(?m)^    byte (\\d+) +bit (\\d+) +(\\d+) +bits? +(\\w+): (.*)$" text)
        collect (list name (princ-to-string (read-bits (parse-integer byte)
                                                       (parse-integer bit)
                                                       (parse-integer width)
                                                       (find-match "\\bbig\\b" type))))))

(defun reads-each-field-where-it-lies ()
  (with-copied-project (folder "layout")
    (let ((fields (list-shown-fields (show "layout" "layout" "--function" "peek")))
          (printed (mapcar #'split-words (split-lines (run-copy folder)))))
      (check-same "the count of fields" (length fields) 6)

      (loop for (name value) in fields
            do (check-same name (assoc name printed :test #'equal) (list name value))))))

(defun places-the-bits-without-a-name ()
  (let ((text (show "layout" "layout" "--function" "peek")))
    (check-line "^    Bits that no field names: 37\\.$" text)
    (check-line "^    byte 1    bit 2  3   bits  no field names them$" text)))

(defun names-the-type-in-a-generic-case ()
  (check-line "^    at 4    12  bytes  Ok: Header, tag 0$"
              (show "layout" "layout" "--function" "peek")))

;;; Sizes and orders

(defun read-reported-size (report name)
  "The first word of the line whose second is the name."
  (loop for line in (split-lines report)
        for words = (split-words line)
        when (equal (second words) name)
          return (first words)))

(defun gives-the-size-of-the-report ()
  (with-copied-project (folder "layout")
    (build-copy folder)

    (let ((size (read-reported-size (report-on folder) "kept")))
      (check-that "the report has the size" size)
      (check-line (format nil "^Reading, a record of ~A bytes, " size)
                  (show "layout" "layout" "--function" "scale")))))

(defun gives-a-smaller-order ()
  (check-line "^    In the order big, value, last, small, flag it would take 16 bytes\\.$"
              (show "layout" "layout" "--function" "scale")))

(defun reorder-fields (source record order)
  "The source with the fields of the record in that order."
  (destructuring-bind (&optional block body)
      (find-match (format nil "(?s)type ~A: record \\{\\n(.*?)\\n\\}" record) source)
    (let ((rows (loop for row in (split-lines body)
                      collect (cons (string-trim " " (first (split-text row ":"))) row))))
      (check-same "the fields of the order"
                  (sort (copy-list order) #'string<)
                  (sort (mapcar #'car rows) #'string<))

      (replace-once source block
                    (replace-once block body
                                  (join-texts (loop for name in order
                                                    collect (cdr (assoc name rows
                                                                        :test #'string=)))
                                              (string #\Newline)))))))

(defun read-order (text)
  "The record that would be smaller, the order of its fields, and its size then."
  (destructuring-bind (whole order size)
      (find-match "(?s)In the order (.*?)\\s+it\\s+would\\s+take\\s+(\\d+)\\s+bytes\\." text)
    (declare (ignore whole))

    (values (second (find-match "(?m)^(\\w+), a record of \\d+ bytes" text))
            (loop for name in (split-text order ",")
                  collect (string-trim '(#\Space #\Newline) name))
            size)))

(defun check-order (project function)
  "Built in the order that it gives, the record takes what it said."
  (with-copied-project (folder project)
    (multiple-value-bind (record order size)
        (read-order (show "layout" project "--function" function))
      (let ((path (join-path folder "src/main.ves")))
        (write-text path (reorder-fields (read-text path) record order)))

      (let ((text (show "layout" folder "--function" function)))
        (check-line (format nil "^~A, a record of ~A bytes, " record size) text)
        (check-no-line "^    In the order" text)))))

(defun keeps-its-word-on-the-order-of-reading ()
  (check-order "layout" "scale"))

(defun keeps-its-word-on-the-order-of-loose ()
  (check-order "fixed" "loose"))

(defun gives-no-order-where-it-has-to-stay ()
  "C takes the first record, a fixed address holds the second and a journal keeps the third."
  (dolist (function '("seen" "placed" "kept"))
    (let ((text (show "layout" "fixed" "--function" function)))
      (check-line "^    Room that holds nothing: 14 bytes\\.$" text)
      (check-no-line "In the order" text))))

;;; Other functions

(defun says-that-there-is-no-type ()
  (check-line "^    It works with no record, layout or choice\\.$"
              (show "layout" "basics" "--function" "share")))

(defun gives-the-frames-of-a-transform ()
  (check-line "^Transform<sensor, body>, a record of 36 bytes, "
              (show "layout" "turning" "--function" "seen")))

(defun names-layout-in-the-help ()
  (check-help "layout"))
