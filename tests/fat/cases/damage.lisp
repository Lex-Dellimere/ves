;;;; Damages tables and folders of images at random, and wants an answer to each command in time.

(in-package :card-tests)

(defparameter *damage-shapes*
  (list (describe-volume "FAT16" 16 1 4200 t)
        (describe-volume "FAT32" 32 1 1000 t)))

(defparameter *first-commands*
  (append (list "mount"
                "append 9000 1 512 kept.bin"
                "append 3000 2 100 a long name of a file.csv")
          (loop for number below 12
                collect (format nil "append 600 ~a 512 filler number ~a" number number))))

(defparameter *damaged-commands*
  (list "mount" "list " "read kept.bin" "read a long name of a file.csv"
        "append 5000 3 512 kept.bin" "append 700 4 512 a new file with a long name.txt"
        "append 100 5 512 filler number 3" "list " "read filler number 5" "free"))

(defun find-areas (image)
  "Gives lists of a first byte and a size, for the parts of a volume that are in use."
  (let* ((shape (read-shape image))
         (begin (find-volume image))
         (folder (if (= (shape-kind shape) 16) (shape-folder-place shape) (shape-data shape)))
         (end (+ (shape-data shape) (* 60 (shape-cluster-size shape)))))
    (list (list begin 90)
          (list (shape-table-place shape) 400)
          (list folder 1600)
          (list folder 1600)
          (list begin (- end begin)))))

(defun damage-image (image chance)
  "Writes over bytes of the tables, the folders and the first block."
  (let ((areas (find-areas image)))
    (loop repeat (choose chance '(1 2 8 60))
          for (first size) = (choose chance areas)
          do (setf (aref image (+ first (draw-below chance size)))
                   (choose chance (list 0 1 2 #xE5 #xFF #x0F #x10 (draw-below chance 256)))))))

(defun is-same-outside (before after)
  "Compares the bytes in front of the volume and the last KB behind it."
  (let ((first (find-volume after))
        (end (- (length before) 1024)))
    (and (= (length before) (length after))
         (is-same-content (subseq before 0 first) (subseq after 0 first))
         (is-same-content (subseq before end) (subseq after end)))))

(defun test-damaged-image (begin number folder)
  "Damages one image and runs all commands on it. Gives the answers and the faults."
  (let ((image (copy-seq begin))
        (path (join-path folder "damaged.img"))
        (target (join-path folder "result.img")))
    (damage-image image (make-chance number))
    (write-bytes path image)

    (handler-case
        (let ((run (run-tool path *damaged-commands* :target target :seconds 20)))
          (list (list-answers run)
                (unless (is-same-outside image (read-bytes target))
                  (list (format nil "round ~a: wrote outside the volume" number)))))
      (error (fault)
        (list '() (list (format nil "round ~a: ~a" number fault)))))))

(defun make-used-image (volume folder)
  "Gives the bytes of a card with some files, and a pattern behind the volume."
  (let ((target (join-path folder "begin.img"))
        (pattern (make-octets 2048)))
    (run-tool (make-image volume folder) *first-commands* :target target)

    (dotimes (i 2048)
      (setf (aref pattern i) (logand i #xFF)))

    (join-octets (list (read-bytes target) pattern))))

(defun test-some-damage (volume first end step)
  "Gives the answers and the faults for each STEP-th number from FIRST on."
  (with-work-folder (folder)
    (loop with begin = (make-used-image volume folder)
          for number from first below end by step
          for (answers faults) = (test-damaged-image begin number folder)
          append answers into all-answers
          append faults into all-faults
          finally (return (list all-answers all-faults)))))

(defun count-answers (answers)
  "Gives a text with each answer and how often it came, the most frequent first."
  (let* ((names (remove-duplicates answers :test #'string=))
         (counts (loop for name in names
                       collect (list name (count name answers :test #'string=)))))
    (format nil "~:{~a ~a~:^, ~}" (sort counts #'> :key #'second))))

(defun test-damaged-volume (volume seed rounds)
  (let ((results (run-jobs
                  (lambda (part) (test-some-damage volume (+ seed part) (+ seed rounds) 3))
                  '(0 1 2)
                  :jobs *jobs*)))
    (list (format nil
                  "~a ~a images: ~a"
                  (volume-name volume)
                  rounds
                  (count-answers (reduce #'append results :key #'first)))
          (reduce #'append results :key #'second))))

(defun test-damage (seed rounds)
  (loop for volume in *damage-shapes*
        collect (test-damaged-volume volume seed (or rounds 300))))
