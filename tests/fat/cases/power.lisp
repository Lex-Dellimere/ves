;;;; Takes the power away at every write of a small workload, and looks at what each cut leaves.

(in-package :card-tests)

(defparameter *cut-shapes*
  (list
   (describe-volume "FAT16, clusters of 512 bytes" 16 1 4200 nil)
   (describe-volume "FAT16, clusters of 2 KB, first folder of 32 names" 16 4 9000 nil "-r" "32")
   (describe-volume "FAT32, clusters of 512 bytes" 32 1 1000 nil)
   (describe-volume "FAT32, clusters of 4 KB on a card with partitions" 32 8 5000 t)))

(defparameter *before-cut*
  (list-changes '("kept.txt" 1 1300)
                '("a kept file with a long name.txt" 2 700)
                '("log.txt" 3 100)
                '("filler number 0" 0 3)
                '("filler number 1" 1 3)
                '("filler number 2" 2 3)))

(defparameter *work-to-cut*
  (list-changes '("log.txt" 4 1500)
                '("a new file with a long name.csv" 5 5000)
                '("log.txt" 6 30)
                '("NEW.TXT" 7 0)
                '("another new file with a long name.csv" 8 513)))

(defparameter *after-cut*
  (list-changes '("log.txt" 9 900)
                '("written after the cut.txt" 10 2100)
                '("NEW.TXT" 11 10)))

(defun check-closed-files (tree whole changing-name)
  "Files that were closed keep their bytes, and no other file appears."
  (append (loop for path in (list-paths whole)
                unless (or (equal path changing-name)
                           (is-same-content (find-file tree path) (gethash path whole)))
                  collect (join-text path " lost bytes that were closed"))
          (loop for path in (list-paths (tree-files tree))
                unless (or (equal path changing-name) (gethash path whole))
                  collect (join-text path " came from nowhere"))))

(defun check-changing-file (tree whole changing)
  "The file that was changing is as before its last change or as after it."
  (let* ((name (change-name changing))
         (found (find-file tree name))
         (old (gethash name whole))
         (empty (make-octets 0))
         (new (join-octets (list (or old empty) (make-change-content changing)))))
    (unless (or (and (null old) (or (null found) (is-same-content found empty)))
                (is-same-content found old)
                (is-same-content found new))
      (list (format nil
                    "~a has ~a bytes, neither as before nor as after"
                    name
                    (length found))))))

(defun check-after-cut (tree whole changing)
  "Compares files with what was closed. CHANGING is the change that the cut met, or NIL."
  (append (mapcar #'show-problem (find-serious (tree-problems tree)))
          (check-closed-files tree whole (when changing (change-name changing)))
          (when changing
            (check-changing-file tree whole changing))))

(defun list-endings (whole changing)
  "Gives the files for each way in which the cut may have ended."
  (if (null changing)
      (list whole)
      (let ((emptied (copy-files whole)))
        (setf (gethash (change-name changing) emptied) (make-octets 0))

        (list whole (add-changes whole (list changing)) emptied))))

(defun check-second-work (tree whole changing)
  "Compares the files after the second workload with each way the cut may have ended."
  (let ((ways (loop for ending in (list-endings whole changing)
                    collect (check-after-cut tree (add-changes ending *after-cut*) nil))))
    (loop for fault in (first (sort ways #'< :key #'length))
          collect (join-text "after the second workload: " fault))))

(defun run-second-work (left folder)
  "Goes on with the volume that a cut left. Gives its files, and faults in the answers."
  (let* ((result (join-path folder "second.img"))
         (commands (append '("mount") (mapcar #'write-command *after-cut*) '("list ")))
         (answers (list-answers (run-tool left commands :target result))))
    (values (read-tree (read-bytes result))
            (unless (and (string= (first answers) "Finished")
                         (string= (first (last answers)) "AtEnd"))
              (list (format nil "does not mount or list: ~a" (first answers)))))))

(defun count-closed (answers)
  "Counts the changes that were done before the cut."
  (or (position "Finished" answers :test-not #'string=) (length answers)))

(defun test-cut (path cut files folder)
  "Cuts the power behind a number of writes, and goes on with the volume that is left."
  (let* ((left (join-path folder "left.img"))
         (commands (list* "mount"
                          (join-text "cut " cut)
                          (mapcar #'write-command *work-to-cut*)))
         (answers (list-answers (run-tool path commands :target left)))
         (closed (count-closed (last answers (length *work-to-cut*))))
         (whole (add-changes files (subseq *work-to-cut* 0 closed)))
         (changing (nth closed *work-to-cut*))
         (first-faults (check-after-cut (read-tree (read-bytes left)) whole changing)))
    (multiple-value-bind (tree answer-faults) (run-second-work left folder)
      (loop for fault in (append first-faults
                                 answer-faults
                                 (check-second-work tree whole changing))
            collect (format nil "cut ~a: ~a" cut fault)))))

(defun prepare-volume (volume folder)
  "Makes a volume with old bytes in its free places and the first files on it."
  (let ((path (make-image volume folder))
        (begin (join-path folder "begin.img")))
    (spoil-clusters path (make-chance 1))
    (spoil-folder path (make-chance 2))
    (run-tool path (cons "mount" (mapcar #'write-command *before-cut*)) :target begin)

    begin))

(defun test-some-cuts (volume part parts)
  "Tests every cut whose number leaves PART. Gives the count of writes and the faults."
  (with-work-folder (folder)
    (let* ((begin (prepare-volume volume folder))
           (commands (cons "mount" (mapcar #'write-command *work-to-cut*)))
           (writes (run-writes (run-tool begin commands)))
           (files (add-changes (make-files '()) *before-cut*)))
      (list writes
            (loop for cut from (1+ part) to writes by parts
                  append (test-cut begin cut files folder))))))

(defun test-cuts (volume)
  "Gives the name and the faults of all cuts on one shape of volume."
  (let ((results (run-jobs (lambda (part) (test-some-cuts volume part 3))
                           '(0 1 2)
                           :jobs *jobs*)))
    (list (format nil "~a with ~a cuts" (volume-name volume) (first (first results)))
          (reduce #'append results :key #'second))))

(defun test-power (seed rounds)
  (declare (ignore seed rounds))

  (mapcar #'test-cuts *cut-shapes*))
