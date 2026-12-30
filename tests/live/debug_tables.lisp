;;;; Reads the section .ves.debug of a program: the names, types, places and lines in it.

(defpackage :debug-tables
  (:use :cl :ves-base)
  (:export #:read-tables #:find-table #:find-row #:list-rows))

(in-package :debug-tables)

(defconstant +version+ 4)
(defconstant +strings-place+ 9 "The table of the letters, to which the names point.")

(defparameter *shapes*
  '((:files :name :kind)
    (:types :name :form :size :item :count :members :member-count (:low 2) (:high 2) :flags :scale
     :unit :align)
    (:members :name :type :offset :width (:value 2) (:low 2) (:high 2))
    (:values :name :type (:address 2) :flags :reactor :file :line :column :end-line :end-column)
    (:reactors :number :name :file :line :column :end-line :end-column)
    (:reactions :name :reactor :function (:address 2) :trigger :file :line :column :end-line
     :end-column (:due 2) (:every 2) (:limit 2))
    (:functions :name :number (:address 2) :size :frame :file :line :column :end-line :end-column
     :last-line)
    (:locals :name :function :type :form :distance :file :line :column :end-line :end-column
     :from-line :from-column)
    (:lines :address :file :line :column :end-line :end-column :statement)
    (:strings)
    (:statements :file :line :column :end-line :end-column)
    (:times (:address 2))
    (:checks :address :code :file :line :column :end-line :end-column :statement))
  "The tables in their order with the fields of a row. A field is a word of 32 bits, or two with the
lower first. A name and a unit are the place and the size of a text.")

(defun read-number (data place size)
  "A number of so many bytes, the lowest first."
  (loop for index from (1- size) downto 0
        for number = (aref data (+ place index)) then (logior (ash number 8)
                                                              (aref data (+ place index)))
        finally (return number)))

(defun read-word (data place)
  (read-number data place 4))

;;; The section in the ELF file

(defstruct header
  "The place of a name among the names, and the place and size of the content."
  name
  place
  size)

(defun read-header (data place is-wide)
  (if is-wide
      (make-header :name (read-word data place)
                   :place (read-number data (+ place 24) 8)
                   :size (read-number data (+ place 32) 8))
      (make-header :name (read-word data place)
                   :place (read-word data (+ place 16))
                   :size (read-word data (+ place 20)))))

(defun read-headers (data is-wide)
  "The headers of all sections, and the one of the section with their names as the second value."
  (let* ((start (if is-wide (read-number data 40 8) (read-word data 32)))
         (counts (if is-wide 58 46))
         (size (read-number data counts 2))
         (headers (loop repeat (read-number data (+ counts 2) 2)
                        for place from start by size
                        collect (read-header data place is-wide))))
    (values headers
            (nth (read-number data (+ counts 4) 2) headers))))

(defun read-name (data place)
  "The text up to the next byte 0."
  (decode-text (subseq data place (position 0 data :start place))))

(defun find-section (data wanted)
  "The content of the section with this name, or NIL."
  (multiple-value-bind (headers names) (read-headers data (= (aref data 4) 2))
    (loop for header in headers
          for place = (header-place header)
          when (string= (read-name data (+ (header-place names) (header-name header))) wanted)
            return (subseq data place (+ place (header-size header))))))

;;; Rows

(defun field-size (field)
  "How many bytes the field takes in a row."
  (if (or (consp field) (member field '(:name :unit)))
      8
      4))

(defun read-text-at (section place strings)
  (let ((start (read-word section place)))
    (decode-text (subseq section
                         (+ strings start)
                         (+ strings start (read-word section (+ place 4)))))))

(defun read-field-at (section place field strings)
  "The name of a field and its value."
  (cond ((consp field) (list (first field) (read-number section place 8)))
        ((member field '(:name :unit)) (list field (read-text-at section place strings)))
        (t (list field (read-word section place)))))

(defun read-row (section start fields strings)
  (loop for field in fields
        for place = start then (+ place size)
        for size = (field-size field)
        append (read-field-at section place field strings)))

(defun read-table (section index fields strings)
  (let ((head (+ 16 (* 8 index)))
        (size (reduce #'+ fields :key #'field-size)))
    (loop repeat (read-word section (+ head 4))
          for start from (read-word section head) by size
          collect (read-row section start fields strings))))

(defun check-start (section)
  (let ((mark (decode-text (subseq section 0 4)))
        (version (read-word section 4))
        (width (read-word section 8)))
    (unless (and (string= mark "VESD")
                 (= version +version+)
                 (member width '(32 64)))
      (error "the section starts with ~A, version ~D, ~D bits" mark version width))))

(defun read-tables (path)
  "A list for each table of its name and its rows, or NIL for a program without the section. A row
is a list of names and values."
  (let ((section (find-section (read-bytes path) ".ves.debug")))
    (when section
      (check-start section)

      (loop with strings = (read-word section (+ 16 (* 8 +strings-place+)))
            for (name . fields) in *shapes*
            for index from 0
            when fields
              collect (cons name (read-table section index fields strings))))))

;;; Looking things up

(defun find-table (tables name)
  (rest (assoc name tables)))

(defun list-rows (rows &rest names-and-values)
  "The rows with these values."
  (remove-if-not (lambda (row)
                   (loop for (name value) on names-and-values by #'cddr
                         always (equal (getf row name) value)))
                 rows))

(defun find-row (rows &rest names-and-values)
  "The only row with these values."
  (let ((found (apply #'list-rows rows names-and-values)))
    (unless (= (length found) 1)
      (error "~D rows have ~S" (length found) names-and-values))

    (first found)))
