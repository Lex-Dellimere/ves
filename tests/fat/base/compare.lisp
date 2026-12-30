;;;; Comparing the files of an image with those that should be there. A fault is a text.

(in-package :card-tests)

(defun make-files (pairs)
  "Makes a table of files from lists of a path and its bytes."
  (let ((files (make-hash-table :test 'equal)))
    (loop for (path content) in pairs
          do (setf (gethash path files) content))

    files))

(defun copy-files (files)
  (let ((copy (make-hash-table :test 'equal)))
    (maphash (lambda (path content) (setf (gethash path copy) content)) files)

    copy))

(defun list-paths (files)
  (loop for path being the hash-keys of files collect path))

(defun append-content (files path content)
  "Puts bytes behind a file of a table, which may not be there yet."
  (setf (gethash path files)
        (join-octets (list (gethash path files (make-octets 0)) content))))

(defun lower-names (files)
  "Gives the same files by their names in small letters."
  (make-files (loop for path being the hash-keys of files using (hash-value content)
                    collect (list (string-downcase path) content))))

(defun show-problem (problem)
  (format nil "~a: ~a" (first problem) (second problem)))

(defun compare-files (found wanted)
  "Gives a fault for each file that is missing, too much or has other bytes."
  (append (loop for path in (list-paths wanted)
                for content = (gethash path found)
                unless content
                  collect (join-text path " is missing")
                unless (or (null content) (is-same-content content (gethash path wanted)))
                  collect (join-text path " has other bytes"))
          (loop for path in (list-paths found)
                unless (gethash path wanted) collect (join-text path " is too much"))))

(defun check-image (path wanted folder)
  "Compares an image with the wanted files, and asks fsck.fat."
  (let ((tree (read-tree (read-bytes path))))
    (append (mapcar #'show-problem (tree-problems tree))
            (compare-files (lower-names (tree-files tree)) (lower-names wanted))
            (judge-image path folder))))

(defun check-answers (said &optional (wanted "Finished"))
  "Gives a fault for each line with another answer."
  (loop for line in said
        unless (string= (said-answer line) wanted)
          collect (join-text (said-words line) ": " (said-answer line))))

(defun list-reads (said)
  "Gives the lines of reads that ended well."
  (remove-if-not (lambda (line)
                   (and (starts-with "read " (said-words line))
                        (string= (said-answer line) "Finished")))
                 said))

(defun check-reads (said wanted)
  "Compares the size and the sum that the program told for each file with the wanted bytes."
  (loop for line in (list-reads said)
        for (path sum) = (multiple-value-list (split-at-last (said-words line) " "))
        for (name size) = (multiple-value-list (split-at-last (subseq path 5) " "))
        for content = (gethash name wanted)
        unless (and (= (parse-integer size) (length content))
                    (= (parse-integer sum) (add-up-content content)))
          collect (join-text name " reads as other bytes")))

(defun count-outcome (tally name faults)
  "Prints and counts the outcome of a test, with some of its faults."
  (if faults
      (count-bad tally
                 (format nil
                         "~a~{~%    ~a~}"
                         name
                         (loop for fault in faults
                               repeat 8
                               collect (cut-text fault 600))))
      (count-good tally name)))
