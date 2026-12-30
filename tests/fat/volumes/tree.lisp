;;;; All files of an image, and what is wrong in the way that leads to them.

(in-package :card-tests)

(defparameter *harmless-after-a-cut* '("tables differ" "lost clusters" "long chain"))

(defstruct (tree (:copier nil))
  files
  problems)

(defstruct walk
  image
  shape
  files
  owners
  problems)

(defun note-problem (walk kind place)
  (push (list kind place) (walk-problems walk)))

(defun note-owners (walk chain)
  (dolist (cluster chain)
    (incf (aref (walk-owners walk) cluster))))

(defun read-chain (walk first path)
  "Follows the clusters of a file or folder, and notes that they have an owner."
  (if (zerop first)
      '()
      (multiple-value-bind (chain has-end) (follow-chain (walk-shape walk) first)
        (unless has-end
          (note-problem walk "broken chain" path))

        (note-owners walk chain)

        chain)))

(defun check-names (walk entries path)
  "Notes a name that stands in a folder twice, in its long or in its short form."
  (loop for (find-name test) in (list (list (lambda (entry) (string-downcase (entry-name entry)))
                                            'equal)
                                      (list #'entry-short 'equalp))
        for seen = (make-hash-table :test test)
        do (dolist (entry entries)
             (let ((name (funcall find-name entry)))
               (when (gethash name seen)
                 (note-problem walk "name twice" (join-text path "/" (entry-name entry))))

               (setf (gethash name seen) t)))))

(defun read-file (walk entry path)
  (let* ((shape (walk-shape walk))
         (chain (read-chain walk (entry-cluster entry) path))
         (needed (ceiling (entry-size entry) (shape-cluster-size shape)))
         (count (length chain)))
    (cond ((< count needed) (note-problem walk "short chain" path))
          ((> count needed) (note-problem walk "long chain" path)))

    (let ((content (read-clusters (walk-image walk) shape (subseq chain 0 (min count needed)))))
      (setf (gethash path (walk-files walk))
            (subseq content 0 (min (entry-size entry) (length content)))))))

(defun read-folder-bytes (walk cluster path)
  "Reads a folder. The first one of FAT16 has the cluster 0 and lies before all clusters."
  (let ((shape (walk-shape walk)))
    (if (zerop cluster)
        (subseq (walk-image walk)
                (shape-folder-place shape)
                (+ (shape-folder-place shape) (shape-folder-size shape)))
        (read-clusters (walk-image walk) shape (read-chain walk cluster path)))))

(defun read-folder (walk cluster path)
  (multiple-value-bind (entries problems)
      (read-entries (read-folder-bytes walk cluster path))
    (loop for (kind place) in problems
          do (note-problem walk kind place))

    (check-names walk entries path)

    (dolist (entry entries)
      (let ((place (string-left-trim "/" (join-text path "/" (entry-name entry)))))
        (if (entry-is-folder entry)
            (read-folder walk (entry-cluster entry) place)
            (read-file walk entry place))))))

(defun check-owners (walk)
  "Notes clusters with two owners, and those that are taken and have none."
  (let* ((shape (walk-shape walk))
         (bad (1- (find-first-end shape)))
         (lost 0))
    (loop for cluster from 2 to (shape-last-cluster shape)
          for count = (aref (walk-owners walk) cluster)
          do (when (> count 1)
               (note-problem walk "cluster of two files" cluster))

             (unless (or (plusp count) (member (find-link shape cluster) (list 0 bad)))
               (incf lost)))

    (when (plusp lost)
      (note-problem walk "lost clusters" lost))))

(defun check-tables (walk)
  (let ((tables (shape-tables (walk-shape walk))))
    (unless (every (lambda (table) (equalp table (first tables))) tables)
      (note-problem walk "tables differ" ""))))

(defun read-tree (image)
  (let* ((shape (read-shape image))
         (walk (make-walk
                :image image
                :shape shape
                :files (make-hash-table :test 'equal)
                :owners (make-array (+ 1 (shape-last-cluster shape)) :initial-element 0))))
    (read-folder walk (shape-root shape) "")
    (check-tables walk)
    (check-owners walk)

    (make-tree :files (walk-files walk) :problems (walk-problems walk))))

(defun find-file (tree path)
  (gethash path (tree-files tree)))

(defun find-serious (problems)
  "Leaves out what a loss of power may leave behind without harm to a file."
  (remove-if (lambda (problem)
               (member (first problem) *harmless-after-a-cut* :test #'string=))
             problems))
