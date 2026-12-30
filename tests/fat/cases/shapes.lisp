;;;; Random work, a full volume and many names, on volumes of many shapes.

(in-package :card-tests)

(defparameter *shapes*
  (list
   (describe-volume "FAT16, clusters of 512 bytes" 16 1 4200 nil "-n" "CARD")
   (describe-volume "FAT16, clusters of 2 KB" 16 4 9000 nil)
   (describe-volume "FAT16, clusters of 8 KB on a card with partitions" 16 16 34000 t)
   (describe-volume "FAT16, one table" 16 1 4200 nil "-f" "1")
   (describe-volume "FAT32, clusters of 512 bytes" 32 1 34000 nil "-n" "CARD")
   (describe-volume "FAT32, clusters of 4 KB on a card with partitions" 32 8 5000 t)
   (describe-volume "FAT32, clusters of 64 KB" 32 128 50000 nil)))

(defparameter *names*
  (list "LOG.TXT" "log2.txt" "Sensor.csv" "temperature of the room.csv" "a.b.c.d" ".hidden"
        "NOENDING" "with space" "eightchr.txt" "ninechars.txt" "[a]+{b}.log"
        (join-text (make-string 100 :initial-element #\x) ".bin")))

(defun append-at-random (files chance)
  "Puts bytes behind one of the files, and gives the command that does the same."
  (let ((name (choose chance *names*))
        (count (choose chance (list 0 1 100 511 512 513 3000 (draw-below chance 20000))))
        (seed (draw-below chance (ash 1 31)))
        (piece (choose chance '(1 7 100 512 512))))
    (append-content files (string-downcase name) (make-content seed count))

    (format nil
            "append ~a ~a ~a ~a"
            count
            seed
            piece
            (if (zerop (draw-below chance 5)) (string-upcase name) name))))

(defun test-random-work (volume chance rounds folder)
  "Appends to files at random and reads them back."
  (let* ((path (make-image volume folder))
         (target (join-path folder "result.img"))
         (files (make-files '()))
         (appends (loop repeat rounds collect (append-at-random files chance)))
         (reads (loop for name in (list-paths files) collect (join-text "read " name)))
         (time (+ 1700000000 (draw-below chance (ash 1 27)))))
    (spoil-clusters path chance)

    (let* ((commands (append (list "mount" (join-text "time " time)) appends reads))
           (said (run-said (run-tool path commands :target target))))
      (append (check-answers said)
              (check-reads said files)
              (check-image target files folder)))))

(defun count-free-bytes (shape)
  (* (shape-cluster-size shape)
     (loop for cluster from 2 to (shape-last-cluster shape)
           count (zerop (find-link shape cluster)))))

(defun test-free-bytes (volume folder)
  "Compares the free bytes with the empty places of the table."
  (let* ((path (make-image volume folder))
         (run (run-tool path '("mount" "free")))
         (wanted (join-text "free " (count-free-bytes (read-shape (read-bytes path)))))
         (words (said-words (second (run-said run)))))
    (unless (string= words wanted)
      (list (join-text "the program says " words ", and the table " wanted)))))

(defun check-full-files (tree)
  "The file that filled the volume keeps the bytes that had room."
  (let* ((content (find-file tree "all of it.bin"))
         (first (join-octets (list (make-content 1 5) (make-content 1 1)))))
    (append (mapcar #'show-problem (tree-problems tree))
            (unless (is-same-content content (make-content 7 (length content)))
              (list "the large file has other bytes"))
            (unless (is-same-content (find-file tree "first.txt") first)
              (list "the small file has other bytes")))))

(defun test-full-volume (volume folder)
  (let* ((path (make-image volume folder))
         (target (join-path folder "result.img"))
         (count (+ 100000 (* 1024 (volume-kilobytes volume))))
         (commands (list "mount"
                         "append 5 1 5 first.txt"
                         (format nil "append ~a 7 500 all of it.bin" count)
                         "append 1 1 1 first.txt"
                         "append 600 3 512 late.txt"
                         "free"))
         (said (run-said (run-tool path commands :target target))))
    (append (check-full-files (read-tree (read-bytes target)))
            (check-answers (list (third said)) "NoRoom")
            (unless (string= (said-words (sixth said)) "free 0")
              (list (said-words (sixth said))))
            (judge-image target folder))))

(defun check-listed-names (said wanted)
  "Compares the names that the program lists with the files."
  (let ((listed (mapcar #'fourth (said-names said))))
    (when (set-exclusive-or listed (list-paths wanted) :test #'string=)
      (list "the list has other names"))))

(defun test-many-names (volume chance folder)
  "Makes files until the folder is full, or 700 of them."
  (let* ((path (make-image volume folder))
         (target (join-path folder "result.img"))
         (names (loop for number below 700 collect (join-text "measurement number " number ".csv")))
         (appends (loop for name in names
                        for number from 0
                        collect (format nil "append 1 ~a 1 ~a" number name))))
    (spoil-clusters path chance)

    (let* ((run (run-tool path (append '("mount") appends '("list ")) :target target))
           (made (count "Finished" (rest (list-answers run)) :test #'string=))
           (refused (count "NoRoom" (list-answers run) :test #'string=))
           (wanted (make-files (loop for name in names
                                     for number below made
                                     collect (list name (make-content number 1))))))
      (append (check-image target wanted folder)
              (check-listed-names (first (last (run-said run))) wanted)
              (unless (eq (plusp refused) (= (volume-kind volume) 16))
                (list (format nil "~a names were made, ~a refused" made refused)))
              (unless (= (+ made refused) 700)
                (list "a name got another answer"))))))

(defun test-shape (volume seed rounds)
  "Gives the name of a shape, and what is wrong after each kind of work on it."
  (let ((chance (make-chance (join-text (volume-name volume) " " seed))))
    (with-work-folder (folder)
      (list (volume-name volume)
            (append (test-random-work volume chance rounds folder)
                    (test-free-bytes volume folder)
                    (test-full-volume volume folder)
                    (test-many-names volume chance folder))))))

(defun test-shapes (seed rounds)
  (test-each (lambda (volume) (test-shape volume seed (or rounds 25))) *shapes* #'volume-name))
