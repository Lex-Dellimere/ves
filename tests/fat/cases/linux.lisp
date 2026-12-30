;;;; Lets the Linux kernel change a volume of the library, and reads it again.

(in-package :card-tests)

(defparameter *kernel-shapes*
  (list (describe-volume "16" 16 1 4200 nil)
        (describe-volume "32" 32 1 2000 nil)))

(defparameter *kernel-files*
  (list-changes '("log.txt" 1 5000)
                '("a longer name.csv" 2 700)
                '("third.bin" 3 40000)))

(defparameter *more-content* (make-content 9 3000))

(defun make-kernel-files ()
  "Gives the files as the kernel should have left them."
  (let ((files (add-changes (make-files '()) (subseq *kernel-files* 0 1))))
    (append-content files "log.txt" *more-content*)
    (append-content files
                    "another and much longer name.csv"
                    (make-change-content (second *kernel-files*)))
    (append-content files "a folder/below/Größe.txt" *more-content*)

    (loop for number from 1 to 40
          do (append-content files
                             (join-text "a folder/file number " number ".txt")
                             (encode-text (format nil "~a~%" number))))

    files))

(defun write-volumes (disk folder)
  "Puts a volume of each kind, with the files on it, on the first disk of the kernel."
  (dolist (volume *kernel-shapes*)
    (run-tool (make-empty-volume volume folder)
              (cons "mount" (mapcar #'write-command *kernel-files*))
              :target (join-text (join-path disk (volume-name volume)) ".img"))))

(defun add-up-md5 (content)
  "Gives the MD5 sum of some bytes, in the letters that md5sum prints."
  (cut-text (decode-text (run-checked '("md5sum") :input content)) 32))

(defun check-printed-sums (printed)
  "The kernel printed the right sum for each file, once for each volume."
  (loop for change in *kernel-files*
        for sum = (add-up-md5 (make-change-content change))
        for line = (join-text sum "  " (change-name change))
        unless (= (count-places line printed) (length *kernel-shapes*))
          collect (join-text "the kernel read other bytes in " (change-name change))))

(defun check-kernel-volume (image folder)
  "Reads and changes a volume that the kernel has changed."
  (let* ((path (join-path folder "changed.img"))
         (target (join-path folder "result.img"))
         (wanted (make-kernel-files))
         (more (list-changes '("log.txt" 5 900)
                             '("a folder/below/new file of the board.txt" 6 100)))
         (commands (append '("mount")
                           (loop for name in (list-paths wanted) collect (join-text "read " name))
                           (mapcar #'write-command more))))
    (write-bytes path image)

    (let ((said (run-said (run-tool path commands :target target))))
      (append (check-answers said)
              (check-reads said wanted)
              (check-image target (add-changes wanted more) folder)))))

(defun check-kernel (folder)
  "Gives what is wrong after the kernel and the library have changed both volumes in turns."
  (let ((disk (join-path folder "files")))
    (fill-disk disk *more-content*)
    (write-volumes disk folder)

    (multiple-value-bind (printed sent) (boot-kernel disk folder)
      (let ((images (unpack-images sent)))
        (append (check-printed-sums printed)
                (unless (= (length images) (length *kernel-shapes*))
                  (list (format nil "~a images came back: ~a" (length images) printed)))
                (loop for image in images
                      for volume in *kernel-shapes*
                      append (loop for fault in (check-kernel-volume image folder)
                                   collect (join-text "FAT" (volume-name volume) ": " fault))))))))

(defun test-linux (seed rounds)
  (declare (ignore seed rounds))

  (test-each (lambda (name)
               (with-work-folder (folder)
                 (list name (check-kernel folder))))
             (list (format nil "the kernel ~a and the library in turns" (find-kernel-release)))
             #'identity))
