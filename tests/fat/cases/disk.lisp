;;;; Keeps files on the ATA disk of a PC in QEMU, through the driver, the cache and FAT.

(in-package :card-tests)

(defparameter *disk-project* "tests/fat/projects/ata")

(defparameter *disk-volumes*
  (list (describe-volume "FAT16 on a disk of 20 MB" 16 4 20480 nil)
        (describe-volume "FAT32 on a disk of 40 MB" 32 1 40960 nil)))

(defparameter *kernel-text*
  (apply #'join-text (loop repeat 40 collect (format nil "a line from the kernel~%")))
  "What the program writes in each run.")

(defun list-pc-words (path)
  (list (find-program "qemu-system-x86_64") "-machine" "pc" "-S"
        "-qtest" "stdio" "-qtest-log" "none" "-display" "none" "-nodefaults"
        "-drive" (join-text "if=ide,format=raw,file=" path)))

(defun ask-port (card line)
  "Hands an access to QEMU, and gives the number that it reads or 0."
  (let ((answer (first (ask-card card (string-right-trim " " line)))))
    (if answer
        (parse-integer answer :start 2 :radix 16)
        0)))

(defun carry-ports (program card)
  "Plays the ports until the program ends. Gives the lines for a person."
  (loop for line = (read-output-line program :seconds *longest-answer*)
        while line
        if (starts-with "#" line)
          collect line
        else
          do (tell-line program (ask-port card line))))

(defun run-kernel (path)
  "Runs the program once with a disk, as after a start of the PC."
  (with-program (qemu (list-pc-words path) :join-errors t)
    (with-program (program (append (split-words (environment-text "RUN" ""))
                                   (list (join-path (find-build *disk-project*)
                                                    "build/program"))))
      (carry-ports program (make-card :program qemu)))))

(defun mark-last-block (path size)
  "Writes the number 48879 into the last block of a disk with SIZE bytes."
  (change-bytes path (- size 512) 512 (lambda (octets) (write-number octets 0 2 #xBEEF))))

(defun list-wanted-lines (volume size)
  "What the program says when the file holds SIZE bytes before."
  (list "# second disk NoDisk 0"
        (format nil "# first disk Finished ~a" (floor (disk-size volume) 512))
        "# last block Finished 48879"
        "# mount Finished 0"
        (format nil "# open Finished ~a" size)
        "# close Finished 0"
        "# kept Finished 0"
        "# behind the end Unready 0"))

(defun check-run (volume path size)
  (let ((said (run-kernel path)))
    (unless (equal said (list-wanted-lines volume size))
      (list (format nil "the program says ~s" said)))))

(defun disk-size (volume)
  "The disk is 1 MB longer than its volume."
  (* 1024 (+ 1024 (volume-kilobytes volume))))

(defun check-disk-files (path)
  (let ((tree (read-tree (read-bytes path)))
        (text (join-text *kernel-text* *kernel-text*)))
    (append (mapcar #'show-problem (tree-problems tree))
            (compare-files (tree-files tree)
                           (make-files (list (list "logs of the kernel.txt"
                                                   (encode-text text))))))))

(defun test-disk-volume (volume)
  (with-work-folder (folder)
    (let ((path (make-empty-volume volume folder)))
      (resize-file path (disk-size volume))
      (mark-last-block path (disk-size volume))

      (list (volume-name volume)
            (append (check-run volume path 0)
                    (check-run volume path (length *kernel-text*))
                    (judge-image path folder)
                    (check-disk-files path))))))

(defun test-large-disk ()
  "The last block of 3 TB has a number that needs more than 32 bits. The file takes no room."
  (with-work-folder (folder)
    (let ((path (write-text (join-path folder "large.img") ""))
          (size (* 3 (ash 1 40))))
      (resize-file path size)
      (mark-last-block path size)

      (let ((said (run-kernel path)))
        (list "a disk of 3 TB"
              (unless (equal (subseq said 0 (min 3 (length said)))
                             (list "# second disk NoDisk 0"
                                   "# first disk Finished 6442450944"
                                   "# last block Finished 48879"))
                (list (format nil "the program says ~s" said))))))))

(defun test-disk (seed rounds)
  (declare (ignore seed rounds))

  (build-project *disk-project*)
  (test-each (lambda (volume) (if volume (test-disk-volume volume) (test-large-disk)))
             (append *disk-volumes* (list nil))
             (lambda (volume) (if volume (volume-name volume) "a disk of 3 TB"))))
