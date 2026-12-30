;;;; Volumes that the library makes itself, on devices full of old bytes.

(in-package :card-tests)

(defstruct format-case
  name
  kilobytes
  form
  kind)

(defparameter *format-cases*
  (loop for (kilobytes form kind) in '((2200 0 16) (4200 0 16) (4201 0 16) (30000 0 16)
                                       (75000 0 16) (34200 32 32) (75000 32 32))
        collect (make-format-case :name (format nil "FAT~a made on ~a KB" kind kilobytes)
                                  :kilobytes kilobytes
                                  :form form
                                  :kind kind)))

(defun make-old-device (path kilobytes chance)
  "Writes a device that holds an older volume and old bytes behind it."
  (let ((octets (make-octets (* 1024 kilobytes)))
        (old (draw-bytes chance 65536)))
    (loop for place from 0 below (length octets) by (length old)
          do (replace octets old :start1 place))

    (write-bytes path octets)))

(defun check-kind (image kind)
  "Other systems tell the forms apart by the clusters alone."
  (let* ((shape (read-shape (read-bytes image)))
         (clusters (1- (shape-last-cluster shape))))
    (unless (if (= kind 16) (<= 4085 clusters 65524) (>= clusters 65525))
      (list (format nil "~a clusters are wrong for FAT~a" clusters kind)))))

(defun test-made-volume (format-case chance rounds folder)
  "Makes a volume, appends to files at random on it and reads them back."
  (let* ((path (join-path folder "device.img"))
         (target (join-path folder "result.img"))
         (files (make-files '()))
         (appends (loop repeat rounds collect (append-at-random files chance)))
         (reads (loop for name in (list-paths files) collect (join-text "read " name))))
    (make-old-device path (format-case-kilobytes format-case) chance)

    (let* ((begin (list (join-text "format " (format-case-form format-case))))
           (said (run-said (run-tool path (append begin '("mount") appends reads)
                                     :target target))))
      (append (check-answers said)
              (check-reads said files)
              (check-kind target (format-case-kind format-case))
              (check-image target files folder)))))

(defun test-cut-format (format-case chance folder)
  "The power fails while a volume is made, so neither the old one nor a new one is there."
  (let ((path (join-path folder "device.img"))
        (target (join-path folder "result.img"))
        (form (join-text "format " (format-case-form format-case))))
    (make-old-device path (format-case-kilobytes format-case) chance)
    (run-tool path (list form) :target target)

    (loop for cut in '(1 2 30 60)
          for said = (run-said (run-tool target (list (join-text "cut " cut) form "mount")))
          for answers = (mapcar #'said-answer said)
          unless (equal answers '("Failed" "NoVolume"))
            collect (format nil "after a cut at write ~a: ~a" cut answers))))

(defun test-format (format-case seed rounds)
  (let ((chance (make-chance (join-text (format-case-name format-case) " " seed))))
    (with-work-folder (folder)
      (list (format-case-name format-case)
            (append (test-made-volume format-case chance rounds folder)
                    (test-cut-format format-case chance folder))))))

(defun test-formats (seed rounds)
  (test-each (lambda (format-case) (test-format format-case seed (or rounds 15)))
             *format-cases*
             #'format-case-name))
