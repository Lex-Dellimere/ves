;;;; Reads a finished program for a chip of 32 bits: its memory, its functions and its entry.

(in-package :small-thumb)

(defstruct part
  "Bytes of the file that lie at an address."
  address
  bytes)

(defstruct place
  "A function of the program."
  name
  start
  end)

(defstruct image
  parts
  places
  entry)

(defun read-half (bytes at)
  (logior (aref bytes at) (ash (aref bytes (1+ at)) 8)))

(defun read-word (bytes at)
  (logior (read-half bytes at) (ash (read-half bytes (+ at 2)) 16)))

(defun is-elf (bytes)
  (and (> (length bytes) 52)
       (= (read-word bytes 0) #x464C457F)
       (= (aref bytes 4) 1)))

(defun read-parts (bytes)
  "The loaded segments of the file."
  (let ((table (read-word bytes 28))
        (size (read-half bytes 42))
        (count (read-half bytes 44)))
    (loop for index below count
          for at = (+ table (* index size))
          when (= (read-word bytes at) 1)
            collect (let ((from (read-word bytes (+ at 4))))
                      (make-part :address (read-word bytes (+ at 8))
                                 :bytes (subseq bytes from
                                                (+ from (read-word bytes (+ at 16)))))))))

(defun read-section (bytes index)
  "The type, the address in the file, the size and the link of a section."
  (let ((at (+ (read-word bytes 32) (* index (read-half bytes 46)))))
    (list (read-word bytes (+ at 4))
          (read-word bytes (+ at 16))
          (read-word bytes (+ at 20))
          (read-word bytes (+ at 24)))))

(defun read-name (bytes at)
  (map 'string #'code-char (subseq bytes at (position 0 bytes :start at))))

(defun read-symbols (bytes section)
  (destructuring-bind (type from size link) section
    (declare (ignore type))
    (let ((names (second (read-section bytes link))))
      (loop for at from from below (+ from size) by 16
            for start = (logandc2 (read-word bytes (+ at 4)) 1)
            for length = (read-word bytes (+ at 8))
            when (and (= (logand (aref bytes (+ at 12)) 15) 2) (plusp length))
              collect (make-place :name (read-name bytes (+ names (read-word bytes at)))
                                  :start start
                                  :end (+ start length))))))

(defun read-places (bytes)
  (let ((symbol-table 2))
    (loop for index below (read-half bytes 48)
          for section = (read-section bytes index)
          when (= (first section) symbol-table)
            append (read-symbols bytes section))))

(defun read-image (bytes)
  (make-image :parts (read-parts bytes)
              :places (sort (read-places bytes) #'< :key #'place-start)
              :entry (logandc2 (read-word bytes 24) 1)))

(defun find-part (image address)
  (find-if (lambda (part)
             (and (<= (part-address part) address)
                  (< (1+ address) (+ (part-address part) (length (part-bytes part))))))
           (image-parts image)))

(defun half-at (image address)
  "The 16 bits at an address, or NIL where the file has none."
  (let ((part (find-part image address)))
    (when part
      (read-half (part-bytes part) (- address (part-address part))))))

(defun place-at (image address)
  "The function that holds an address, or NIL."
  (find-if (lambda (place)
             (and (<= (place-start place) address) (< address (place-end place))))
           (image-places image)))
