;;;; Takes a UF2 file into flash as the USB drive of the boot ROM does, and checks what the ROM
;;;; checks.

(defpackage :uf2-image
  (:use :cl :words :octets :core-state :chip-state)
  (:export #:load-uf2 #:read-uf2-family #:read-flash-word))

(in-package :uf2-image)

(defconstant +block-size+ 512)
(defconstant +data-size+ 256)
(defconstant +data-start+ 32)
(defconstant +last-mark+ #x0AB16F30)
(defconstant +searched+ 4096 "The boot ROM looks for the image block in this much of the flash.")

(defun read-flash-word (chip offset)
  (read-little (memory-flash (chip-memory chip)) offset 4))

;;; The file

(defun read-words (data start count)
  (loop for index from 0 below count
        collect (read-little data (+ start (* 4 index)) 4)))

(defun check-block (block index count family)
  "Gives the place in flash where the 256 bytes of a block belong."
  (let* ((words (read-words block 0 8))
         (address (fourth words)))
    (unless (and (equal words (list #x0A324655 #x9E5D5157 #x2000 address +data-size+ index count
                                    family))
                 (= (read-little block (- +block-size+ 4) 4) +last-mark+))
      (stop-run "block ~D of the UF2 file is wrong: ~{~A~^, ~}" index (mapcar #'write-hex words)))

    (unless (and (zerop (mod address +data-size+))
                 (<= +flash+ address (- (+ +flash+ +flash-size+) +data-size+)))
      (stop-run "block ~D of the UF2 file goes to ~A" index (write-hex address)))

    (unless (every #'zerop (subseq block (+ +data-start+ +data-size+) (- +block-size+ 4)))
      (stop-run "block ~D of the UF2 file has data behind its 256 bytes" index))

    (- address +flash+)))

(defun take-block (memory block place)
  (setf (memory-image-end memory) (max (memory-image-end memory) (+ place +data-size+)))
  (replace (memory-flash memory) block
           :start1 place
           :start2 +data-start+
           :end2 (+ +data-start+ +data-size+)))

(defun read-uf2-family (path)
  "The number that says which chips take the file."
  (let ((data (read-octets path)))
    (when (< (length data) +block-size+)
      (stop-run "the UF2 file has no whole block"))

    (read-little data 28 4)))

(defun load-uf2 (chip path)
  (let ((data (read-octets path)))
    (when (or (zerop (length data)) (plusp (mod (length data) +block-size+)))
      (stop-run "the UF2 file is no whole number of blocks of 512 bytes"))

    (loop with count = (floor (length data) +block-size+)
          for index from 0 below count
          for block = (subseq data (* index +block-size+) (* (1+ index) +block-size+))
          do (take-block (chip-memory chip)
                         block
                         (check-block block index count (model-uf2-family (chip-model chip)))))

    (funcall (or (model-check-image (chip-model chip)) #'check-image-block) chip)))

;;; The image block

(defun find-image-block (chip)
  "The place of the block in the first 4 KiB of flash that names an Arm program."
  (or (loop for offset from 0 below (- +searched+ 16) by 4
            when (= (read-flash-word chip offset) #xFFFFDED3)
              return offset)
      (stop-run "the first 4 KiB of flash hold no image block")))

(defun read-item-size (word)
  (ldb (byte (if (logbitp 7 word) 16 8) 8) word))

(defun read-items (chip start)
  "The items of an image block, each as its words, and the place behind them."
  (loop with items = '()
        with place = start
        for word = (read-flash-word chip place)
        for size = (read-item-size word)
        while (and (< place +searched+) (/= (ldb (byte 8 0) word) #xFF))
        do (when (zerop size)
             (stop-run "an item of the image block has no size"))

           (push (read-words (memory-flash (chip-memory chip)) place size) items)
           (incf place (* 4 size))
        finally (return (values (nreverse items) place))))

(defun check-image-block (chip)
  (multiple-value-bind (items end) (read-items chip (+ (find-image-block chip) 4))
    (let ((total (reduce #'+ items :key #'length)))
      (unless (= (read-flash-word chip end) (logior #xFF (ash total 8)))
        (stop-run "the last item of the image block does not give the size of the items")))

    (unless (zerop (read-flash-word chip (+ end 4)))
      (stop-run "the image block points at a second block"))

    (unless (= (read-flash-word chip (+ end 8)) #xAB123579)
      (stop-run "the image block has no end mark"))

    (unless (equal (first items) '(#x10210142))
      (stop-run "the image block does not name a Secure Arm program for the RP2350"))))
