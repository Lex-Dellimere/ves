;;;; Boots examples/kernel_disk in QEMU, which writes a line to its disk at each start.

(in-package :card-tests)

(defparameter *kernel-project* "examples/kernel_disk")

(defparameter *boot-line* (encode-text (format nil "started~%")))

(defparameter *long-log-size* 4080
  "The kernel reads up to 4,096 bytes, so two lines of 8 bytes go behind these, and no third one.")

(defun list-boot-words (path)
  (list (find-program "qemu-system-x86_64") "-M" "pc" "-cpu" "max" "-net" "none"
        "-display" "none" "-monitor" "none" "-serial" "stdio"
        "-device" "isa-debug-exit,iobase=0xf4,iosize=4"
        "-drive" (join-text "if=ide,format=raw,file=" path)
        "-kernel" (join-path (find-build *kernel-project*) "build/program")))

(defun start-kernel-disk (path)
  "Starts the PC once. Gives what the kernel said, and whether it ended well."
  (let ((outcome (run-program (list-boot-words path) :join-errors t :seconds 20)))
    (values (remove #\Return (outcome-output outcome))
            (has-succeeded outcome))))

(defun list-boot-lines (volume text)
  "What the kernel says when boot.log holds TEXT after its line."
  (list " frames are free"
        "the map is in use"
        (format nil "mounted a disk of ~a blocks" (* 2 (volume-kilobytes volume)))
        (format nil "boot.log has ~a bytes and tells of ~a starts"
                (length text)
                (count 10 text))))

(defun read-frame-count (printed)
  (parse-integer printed
                 :start (1+ (or (position-if-not #'digit-char-p printed
                                                 :end (search " frames are free" printed)
                                                 :from-end t)
                                -1))
                 :junk-allowed t))

(defun check-frames (printed)
  "128 MB have 32,768 frames. The program takes 5,120, and the firmware keeps less than 256."
  (let ((count (read-frame-count printed)))
    (unless (and count (< 27392 count 27648))
      (list (format nil "~a frames are free" count)))))

(defun check-kernel-start (volume path text)
  (multiple-value-bind (printed ends-well) (start-kernel-disk path)
    (append (loop for line in (list-boot-lines volume text)
                  unless (contains line printed)
                    collect (format nil "the kernel does not say: ~a" line))
            (check-frames printed)
            (unless ends-well
              (list (join-text "the kernel ends badly: " printed))))))

(defun check-refusal (path)
  "A log that is too long for the kernel makes it end with a word about it."
  (multiple-value-bind (printed ends-well) (start-kernel-disk path)
    (when (or ends-well (not (contains "has over 4,096 bytes" printed)))
      (list (join-text "the kernel takes a log that is too long: " printed)))))

(defun check-boot-files (path text)
  (let ((tree (read-tree (read-bytes path))))
    (append (mapcar #'show-problem (tree-problems tree))
            (compare-files (tree-files tree)
                           (make-files (list (list "boot.log" text)))))))

(defun test-boot-volume (volume)
  "Starts the kernel twice on an empty volume."
  (with-work-folder (folder)
    (let* ((path (make-empty-volume volume folder))
           (both (join-octets (list *boot-line* *boot-line*))))
      (list (join-text "a kernel with " (volume-name volume))
            (append (check-kernel-start volume path *boot-line*)
                    (check-kernel-start volume path both)
                    (judge-image path folder)
                    (check-boot-files path both))))))

(defun test-long-log (volume)
  "Starts the kernel three times on a volume with a log that has room for two more lines."
  (with-work-folder (folder)
    (let* ((path (join-path folder "filled.img"))
           (content (make-content 9 *long-log-size*))
           (first-text (join-octets (list content *boot-line*)))
           (second-text (join-octets (list first-text *boot-line*))))
      (run-tool (make-empty-volume volume folder)
                (list "mount" (format nil "append ~a 9 300 boot.log" *long-log-size*))
                :target path)

      (list (join-text "a long log with " (volume-name volume))
            (append (check-kernel-start volume path first-text)
                    (check-kernel-start volume path second-text)
                    (check-refusal path)
                    (judge-image path folder)
                    (check-boot-files path (join-octets (list second-text *boot-line*))))))))

(defun test-boot (seed rounds)
  (declare (ignore seed rounds))

  (build-tool)
  (build-project *kernel-project*)

  (append (test-each #'test-boot-volume *disk-volumes* #'volume-name)
          (test-each #'test-long-log *disk-volumes* #'volume-name)))
