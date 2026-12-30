;;;; Images made and judged by the programs of other people: mkfs.fat, fsck.fat and QEMU.

(in-package :card-tests)

(defstruct volume
  name
  kind
  cluster-blocks
  kilobytes
  has-partitions
  options)

(defun describe-volume (name kind cluster-blocks kilobytes has-partitions &rest options)
  (make-volume :name name
               :kind kind
               :cluster-blocks cluster-blocks
               :kilobytes kilobytes
               :has-partitions has-partitions
               :options options))

(defun make-empty-volume (volume folder)
  "Makes an empty volume with mkfs.fat, and gives its path."
  (let ((path (join-path folder "empty.img")))
    (when (is-file path)
      (delete-path path))

    (run-checked (append (list (find-program "mkfs.fat") "-C"
                               "-F" (join-text (volume-kind volume))
                               "-s" (join-text (volume-cluster-blocks volume)))
                         (volume-options volume)
                         (list path (join-text (volume-kilobytes volume)))))

    path))

(defun write-partition (start place kind first blocks)
  "Writes a line of the list of partitions."
  (write-number start (+ place 4) 1 kind)
  (write-number start (+ place 8) 4 first)
  (write-number start (+ place 12) 4 blocks))

(defun add-partitions (path volume folder)
  "Puts a volume into the second partition of a card, behind one of another kind."
  (let* ((first 2048)
         (start (make-octets (* 512 first)))
         (content (read-bytes path))
         (kind (if (= (volume-kind volume) 32) #x0C #x06)))
    (write-partition start 446 #x83 64 512)
    (write-partition start 462 kind first (floor (length content) 512))
    (write-number start 510 2 #xAA55)

    (write-bytes (join-path folder "card.img") (join-octets (list start content)))))

(defun make-image (volume folder)
  "Makes an empty volume, inside a partition when it asks for that."
  (let ((path (make-empty-volume volume folder)))
    (if (volume-has-partitions volume)
        (add-partitions path volume folder)
        path)))

(defun change-bytes (path place size function)
  "Gives FUNCTION some bytes of a file, writes them back, and gives what FUNCTION gave."
  (with-open-file (stream (sb-ext:parse-native-namestring path)
                          :direction :io
                          :if-exists :overwrite
                          :element-type '(unsigned-byte 8))
    (let ((octets (make-octets size)))
      (file-position stream place)
      (read-sequence octets stream)

      (prog1 (funcall function octets)
        (file-position stream place)
        (write-sequence octets stream)))))

(defun resize-file (path size)
  "Cuts a file off, or adds zeros that take no room on the disk."
  (run-checked (list (find-program "truncate") "-s" (join-text size) path)))

(defun shrink-start (start clusters)
  "Gives a first block fewer clusters, and gives the blocks of the volume."
  (let* ((before (+ (read-number start 14 2)
                    (* (aref start 16) (read-number start 22 2))
                    (floor (read-number start 17 2) 16)))
         (total (+ before (* clusters (aref start 13)))))
    (write-number start 32 4 total)

    total))

(defun make-from-folder (source path)
  "Lets QEMU write a folder as FAT16 of 504 MB, and keeps 4,400 clusters of it."
  (run-checked (list (find-program "qemu-img") "convert" "-O" "raw"
                     (join-text "fat:16:" source)
                     path))

  (let* ((first (change-bytes path 0 512 (lambda (start) (read-number start 454 4))))
         (total (change-bytes path
                              (* 512 first)
                              512
                              (lambda (start) (shrink-start start 4400)))))
    (resize-file path (* 512 (+ first total)))))

(defun cut-volume (path folder)
  "Gives a file with the volume alone, as fsck.fat wants it."
  (let ((first (find-volume (read-first-bytes path 512))))
    (if (zerop first)
        path
        (write-bytes (join-path folder "volume.img") (subseq (read-bytes path) first)))))

(defun judge-image (path folder)
  "Gives what fsck.fat has against an image, as a list of no text or one."
  (let ((outcome (run-program (list (find-program "fsck.fat") "-n" (cut-volume path folder))
                              :join-errors t
                              :seconds 60)))
    (unless (has-succeeded outcome)
      (list (join-text "fsck.fat says " (outcome-output outcome))))))

(defun read-image (path)
  "The bytes of a card. The card before it leaves the memory first, since two may not fit."
  (sb-ext:gc :full t)
  (read-bytes path))

(defun spoil-clusters (path chance)
  "Puts old bytes into every free cluster, as on a card that was in use before."
  (let* ((image (read-image path))
         (shape (read-shape image))
         (old (draw-bytes chance (shape-cluster-size shape))))
    (loop for cluster from 2 to (shape-last-cluster shape)
          when (zerop (find-link shape cluster))
            do (replace image old :start1 (find-cluster shape cluster)))

    (write-bytes path image)))

(defun spoil-folder (path chance)
  "Puts old bytes behind the end of the outermost folder, which fsck.fat takes for names."
  (let* ((image (read-image path))
         (shape (read-shape image))
         (root (shape-root shape))
         (first (if (zerop root) (shape-folder-place shape) (find-cluster shape root)))
         (size (if (zerop root) (shape-folder-size shape) (shape-cluster-size shape)))
         (end (loop for place from first below (+ first size) by 32
                    when (zerop (aref image place)) return (1+ place))))
    (replace image (draw-bytes chance (- (+ first size) end)) :start1 end)
    (write-bytes path image)))
