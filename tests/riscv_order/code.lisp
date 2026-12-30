;;;; The instructions of the section .text of an ELF file, as words of 2 or 4 bytes.

(in-package :riscv-order)

(defun read-little (bytes place size)
  (loop for i below size
        sum (ash (aref bytes (+ place i)) (* 8 i))))

(defstruct section
  name
  place
  length)

(defun read-section (bytes header is-wide)
  (make-section :name (read-little bytes header 4)
                :place (read-little bytes (+ header (if is-wide 24 16)) (if is-wide 8 4))
                :length (read-little bytes (+ header (if is-wide 32 20)) (if is-wide 8 4))))

(defun read-name (bytes start)
  (map 'string #'code-char (subseq bytes start (position 0 bytes :start start))))

(defun find-text-section (bytes)
  (let* ((is-wide (= (aref bytes 4) 2))
         (first-header (if is-wide (read-little bytes 40 8) (read-little bytes 32 4)))
         (sizes (if is-wide 58 46))
         (size (read-little bytes sizes 2))
         (sections (loop for i below (read-little bytes (+ sizes 2) 2)
                         collect (read-section bytes (+ first-header (* size i)) is-wide)))
         (names (nth (read-little bytes (+ sizes 4) 2) sections)))
    (or (find ".text" sections
              :key (lambda (section)
                     (read-name bytes (+ (section-place names) (section-name section))))
              :test #'string=)
        (error "the program has no section .text"))))

(defun read-code-words (bytes)
  "A vector of the instructions in their order."
  (let* ((section (find-text-section bytes))
         (place (section-place section))
         (end (+ place (section-length section)))
         (words (make-array 0 :adjustable t :fill-pointer 0)))
    (loop while (< place end)
          do (let* ((half (read-little bytes place 2))
                    (is-long (and (= (logand half 3) 3) (<= (+ place 4) end))))
               (vector-push-extend (if is-long (read-little bytes place 4) half) words)
               (incf place (if is-long 4 2))))

    words))
