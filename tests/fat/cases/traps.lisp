;;;; Damage and old bytes that chance seldom puts where they do harm.

(in-package :card-tests)

(defparameter *spoiled-shapes*
  (list (describe-volume "FAT16" 16 1 4200 nil)
        (describe-volume "FAT32" 32 4 8000 nil)))

(defun list-small-files ()
  "Gives 40 files whose names take one place of a folder each."
  (loop for number below 40
        collect (make-change :name (join-text "N" number ".TXT") :seed number :count 1)))

(defun list-names-said (run)
  "Gives the names that the last command listed."
  (mapcar #'fourth (said-names (first (last (run-said run))))))

(defun test-full-blocks (volume folder)
  "Fills blocks of a folder to their last place, with old bytes behind them."
  (let ((path (make-image volume folder))
        (target (join-path folder "result.img"))
        (changes (list-small-files)))
    (spoil-folder path (make-chance 3))

    (let* ((commands (append '("mount") (mapcar #'write-command changes) '("list ")))
           (run (run-tool path commands :target target))
           (tree (read-tree (read-bytes target)))
           (wanted (add-changes (make-files '()) changes)))
      (append (check-answers (butlast (run-said run)))
              (check-listed-names (first (last (run-said run))) wanted)
              (mapcar #'show-problem (tree-problems tree))
              (compare-files (tree-files tree) wanted)))))

(defun close-ring (path)
  "Lets the first cluster of the outermost folder lead to itself."
  (let* ((image (read-bytes path))
         (shape (read-shape image))
         (root (shape-root shape)))
    (write-number image (+ (shape-table-place shape) (* 4 root)) 4 root)
    (write-bytes path image)))

(defun test-ring (folder)
  "Looks for a file in a folder whose clusters have no end."
  (let ((path (make-image (describe-volume "FAT32" 32 1 1000 nil) folder))
        (target (join-path folder "result.img"))
        (commands '("read missing.txt" "append 1 1 1 missing.txt")))
    (run-tool path
              (cons "mount" (mapcar #'write-command (list-small-files)))
              :target target)
    (close-ring target)

    (let ((run (run-tool target (cons "mount" commands) :seconds 20)))
      (check-answers (rest (run-said run)) "Damaged"))))

(defun break-name (path)
  "Puts a line break into the long name that begins with these letters."
  (let* ((image (read-bytes path))
         (start (coerce '(#x61 0 #x20 0 #x6C 0 #x6F 0 #x6E 0) 'octets))
         (place (search start image)))
    (setf (aref image (+ place 4)) #x0A)
    (write-bytes path image)))

(defun test-line-break (folder)
  "A name with a line break in it comes as its short one."
  (let ((path (make-image (describe-volume "FAT16" 16 1 4200 nil) folder))
        (target (join-path folder "result.img")))
    (run-tool path '("mount" "append 9 1 9 a long name.csv") :target target)
    (break-name target)

    (let ((names (list-names-said (run-tool target '("mount" "list ")))))
      (unless (equal names '("ALONGN~1.CSV"))
        (list (format nil "the program lists ~s" names))))))

(defparameter *traps*
  (list (list "FAT16, old bytes behind full blocks"
              (lambda (folder) (test-full-blocks (first *spoiled-shapes*) folder)))
        (list "FAT32, old bytes behind full blocks"
              (lambda (folder) (test-full-blocks (second *spoiled-shapes*) folder)))
        (list "a folder whose clusters form a ring" #'test-ring)
        (list "a line break in a name" #'test-line-break)))

(defun test-trap (trap)
  (destructuring-bind (name function) trap
    (with-work-folder (folder)
      (list name (funcall function folder)))))

(defun test-traps (seed rounds)
  (declare (ignore seed rounds))

  (test-each #'test-trap *traps* #'first))
