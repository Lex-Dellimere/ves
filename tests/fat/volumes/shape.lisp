;;;; Where the parts of a FAT16 or FAT32 volume lie, read apart from the library.

(in-package :card-tests)

(defstruct shape
  kind
  cluster-size
  table-place
  tables
  root
  folder-place
  folder-size
  data
  last-cluster)

(defun find-volume (image)
  "Gives the place of the first byte of the volume."
  (if (and (member (aref image 0) '(#xEB #xE9))
           (= (read-number image 11 2) 512))
      0
      (find-partition image)))

(defun find-partition (image)
  (loop for place from 446 below 510 by 16
        when (member (aref image (+ place 4)) '(#x04 #x06 #x0B #x0C #x0E))
          return (* 512 (read-number image (+ place 8) 4))
        finally (error "no volume")))

(defun read-table (image place count size)
  "Reads the entries of a table, each of SIZE bytes."
  (declare (type octets image) (type fixnum place count size))

  (let ((table (make-array count :element-type '(unsigned-byte 32))))
    (dotimes (i count table)
      (setf (aref table i) (read-number image (+ place (* i size)) size)))))

(defun read-shape (image)
  (let* ((begin (find-volume image))
         (cluster-size (* 512 (aref image (+ begin 13))))
         (table-count (aref image (+ begin 16)))
         (small-total (read-number image (+ begin 19) 2))
         (small-table (read-number image (+ begin 22) 2))
         (total (if (zerop small-total) (read-number image (+ begin 32) 4) small-total))
         (kind (if (zerop small-table) 32 16))
         (table-size (* 512 (if (= kind 32) (read-number image (+ begin 36) 4) small-table)))
         (first-table (+ begin (* 512 (read-number image (+ begin 14) 2))))
         (folder-place (+ first-table (* table-count table-size)))
         (folder-size (* 32 (read-number image (+ begin 17) 2)))
         (data (+ folder-place folder-size))
         (count (floor (- (+ begin (* 512 total)) data) cluster-size)))
    (make-shape
     :kind kind
     :cluster-size cluster-size
     :table-place first-table
     :tables (loop for number below table-count
                   collect (read-table image
                                       (+ first-table (* number table-size))
                                       (+ count 2)
                                       (/ kind 8)))
     :root (if (= kind 32) (read-number image (+ begin 44) 4) 0)
     :folder-place folder-place
     :folder-size folder-size
     :data data
     :last-cluster (1+ count))))

(defun find-link (shape cluster)
  "Gives what the first table says of a cluster, without the 4 bits that FAT32 leaves out."
  (logand (aref (first (shape-tables shape)) cluster) #x0FFFFFFF))

(defun find-first-end (shape)
  (if (= (shape-kind shape) 32) #x0FFFFFF8 #xFFF8))

(defun find-cluster (shape cluster)
  "Gives the place of the first byte of a cluster."
  (+ (shape-data shape) (* (- cluster 2) (shape-cluster-size shape))))

(defun follow-chain (shape first)
  "Gives the clusters from FIRST on, and whether they stop at an end."
  (loop with last = (shape-last-cluster shape)
        for cluster = first then (find-link shape cluster)
        for count from 0
        while (and (<= 2 cluster last) (<= count last))
        collect cluster into chain
        finally (return (values chain (>= cluster (find-first-end shape))))))

(defun read-clusters (image shape chain)
  "Joins the bytes of some clusters."
  (declare (type octets image))

  (let* ((size (shape-cluster-size shape))
         (joined (make-octets (* size (length chain)))))
    (declare (type octets joined))

    (loop for cluster in chain
          for place from 0 by size
          for from = (find-cluster shape cluster)
          do (replace joined image :start1 place :start2 from :end2 (+ from size)))

    joined))
