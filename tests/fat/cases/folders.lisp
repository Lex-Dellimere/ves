;;;; Reads folders and names that QEMU wrote, and appends to files among them.

(in-package :card-tests)

(defun repeat-letter (count)
  (make-string count :initial-element #\n))

(defparameter *folder-files*
  (append
   (list (list "UPPER.TXT" (encode-text "short"))
         (list "Größe der Bäume.txt" (encode-text "five trees"))
         (list "logs/big.bin" (make-content 5 70000))
         (list "logs/2026/12/a rather long name for a small file.csv"
               (encode-text (format nil "a,b~%")))
         (list (join-text "logs/2026/12/" (code-char #x1F600) " and " (code-char #x2603) ".md")
               (encode-text "units of two and of one"))
         (list "logs/2026/12/empty" (make-octets 0))
         (list (join-text "many/" (repeat-letter 200) ".txt") (encode-text "the longest name")))
   (loop for number below 150
         collect (list (join-text "many/file number " number ".txt") (make-octets 1 number)))))

(defparameter *added-to-folders*
  (list-changes '("logs/big.bin" 6 40000)
                '("LOGS/2026/12/a new file.csv" 7 9000)
                '("many/another new file.txt" 8 10)
                '("UPPER.TXT" 9 1)))

(defparameter *wanted-answers*
  (list '("read logs" "WrongKind")
        '("read UPPER.TXT/x" "WrongKind")
        '("read none/x" "NotFound")
        '("read logs/none" "NotFound")
        '("read /logs//big.bin" "Finished")
        '("read logs/../UPPER.TXT" "NotFound")
        '("append 1 1 1 logs" "WrongKind")
        '("append 1 1 1 " "WrongKind")
        '("append 1 1 1 none/x" "NotFound")
        '("append 1 1 1 bad*name" "WrongName")
        '("append 1 1 1 point." "WrongName")
        (list (join-text "append 1 1 1 " (repeat-letter 196)) "WrongName")
        (list (join-text "append 1 1 1 " (repeat-letter 195)) "Finished")
        '("append 1 1 1 größe.txt" "WrongName")
        '("append 1 1 1 größe der bäume.txt" "Finished")
        '("list UPPER.TXT" "WrongKind")
        '("list none" "NotFound")))

(defun write-files (folder files)
  (loop for (path content) in files
        do (write-bytes (join-path folder path) content)))

(defun list-folder (path)
  "Gives the kind, size and name of all that stands in a folder, as the program lists them."
  (let ((found '()))
    (loop for (name content) in *folder-files*
          when (starts-with path name)
            do (destructuring-bind (first &optional rest)
                   (split-at-most (subseq name (length path)) #\/ 2)
                 (pushnew (if rest
                              (list "folder" "0" first)
                              (list "file" (join-text (length content)) first))
                          found
                          :test #'equal)))

    found))

(defun check-list (line)
  "Compares the names that the program lists for a folder with those that were written."
  (let* ((path (string-right-trim "/" (subseq (said-words line) 5)))
         (wanted (list-folder (if (string= path "") "" (join-text path "/"))))
         (found (loop for (kind size nil name) in (said-names line)
                      collect (list kind size name)))
         (wrong (set-exclusive-or found wanted :test #'equal)))
    (when wrong
      (list (format nil "the folder ~s lists ~s" path (first wrong))))))

(defun is-list-line (line)
  (starts-with "list " (said-words line)))

(defun check-answer-to-each (image)
  "Asks for paths of all kinds and compares the answers."
  (let ((run (run-tool image (cons "mount" (mapcar #'first *wanted-answers*)))))
    (loop for line in (rest (run-said run))
          for (nil wanted) in *wanted-answers*
          append (check-answers (list line) wanted))))

(defun list-folder-commands ()
  (append (list "mount" "list " "list logs" "list logs/2026" "list logs/2026/12/" "list many")
          (loop for (path) in *folder-files* collect (join-text "read " path))
          (mapcar #'write-command *added-to-folders*)))

(defun make-changed-files ()
  "Gives the files as they are after the appends, by their names in small letters."
  (let ((files (lower-names (make-files *folder-files*))))
    (dolist (change *added-to-folders* files)
      (append-content files
                      (string-downcase (change-name change))
                      (make-change-content change)))))

(defun check-changed-image (path)
  (let ((tree (read-tree (read-bytes path))))
    (append (mapcar #'show-problem (tree-problems tree))
            (compare-files (lower-names (tree-files tree)) (make-changed-files)))))

(defun check-folders (folder)
  "Gives what is wrong after work on an image that QEMU made of a folder."
  (let ((source (join-path folder "source"))
        (image (join-path folder "image.img"))
        (result (join-path folder "result.img")))
    (write-files source *folder-files*)
    (make-from-folder source image)

    (let ((said (run-said (run-tool image (list-folder-commands) :target result))))
      (append (loop for line in (remove-if-not #'is-list-line said) append (check-list line))
              (check-answers (remove-if #'is-list-line said))
              (check-reads said (make-files *folder-files*))
              (check-changed-image result)
              (check-answer-to-each image)))))

(defun test-folders (seed rounds)
  (declare (ignore seed rounds))

  (test-each (lambda (name)
               (with-work-folder (folder)
                 (list name (check-folders folder))))
             '("folders and names that QEMU wrote")
             #'identity))
