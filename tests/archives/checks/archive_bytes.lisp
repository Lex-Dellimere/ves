;;;; Reads and changes the numbers of an ar archive and of the ELF objects in it.

(in-package :ves-archives)

(defun read-number (data start size)
  "A number of so many bytes, the lowest first."
  (loop for i below size
        sum (ash (aref data (+ start i)) (* 8 i))))

(defun change-number (data start size value &key is-big)
  "A copy of the bytes with the number written at the place."
  (let ((changed (copy-seq data)))
    (dotimes (i size changed)
      (let ((shift (* 8 (if is-big
                            (- size 1 i)
                            i))))
        (setf (aref changed (+ start i)) (ldb (byte 8 shift) value))))))

(defstruct member-place
  name
  head
  start
  size)

(defun read-member-size (data head)
  (parse-integer (string-trim " " (decode-text (subseq data (+ head 48) (+ head 58))))))

(defun list-members (data)
  (loop with place = 8
        while (< place (length data))
        collect (let ((size (read-member-size data place)))
                  (prog1 (make-member-place
                          :name (string-trim " " (decode-text (subseq data place (+ place 16))))
                          :head place
                          :start (+ place 60)
                          :size size)
                    (incf place (+ 60 size (logand size 1)))))))

(defun is-object (member)
  (not (starts-with "/" (member-place-name member))))

(defstruct section-place
  head
  kind
  offset
  size)

(defun list-sections (data start)
  "The sections of the object that begins at start."
  (let ((table (read-number data (+ start (if (is-arm) 32 40)) (if (is-arm) 4 8)))
        (count (read-number data (+ start (if (is-arm) 48 60)) 2))
        (entry (if (is-arm) 40 64))
        (width (if (is-arm) 4 8))
        (away (if (is-arm) 16 24)))
    (loop for index below count
          collect (let ((head (+ start table (* index entry))))
                    (make-section-place
                     :head head
                     :kind (read-number data (+ head 4) 4)
                     :offset (+ start (read-number data (+ head away) width))
                     :size (read-number data (+ head away width) width))))))

(defun find-first-object (data)
  "The place of the first member that is an object."
  (member-place-start (find-if #'is-object (list-members data))))

(defun find-section (data kind)
  "The first section of a kind in the first object."
  (find kind (list-sections data (find-first-object data)) :key #'section-place-kind))

(defun change-relocation (data place size value)
  "Changes a number of the first relocation of the first object."
  (change-number data (+ (section-place-offset (find-section data 4)) place) size value))

(defun change-section (data kind place size value)
  (change-number data (+ (section-place-head (find-section data kind)) place) size value))

(defun change-object (data place size value)
  (change-number data (+ (find-first-object data) place) size value))

(defun spoil-index (data)
  "An index of the archive that names places and functions that are not there."
  (let* ((index (first (list-members data)))
         (start (member-place-start index))
         (size (member-place-size index)))
    (assert (string= (member-place-name index) "/"))

    (let ((count (loop for i below 4
                       sum (ash (aref data (+ start i)) (* 8 (- 3 i)))))
          (changed (copy-seq data)))
      (dotimes (number count)
        (setf changed (change-number changed (+ start 4 (* number 4)) 4 (+ #x7FFF0000 number)
                                     :is-big t)))

      (fill changed (char-code #\x) :start (+ start 4 (* count 4)) :end (+ start size))

      changed)))
