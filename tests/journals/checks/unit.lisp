;;;; A flash driver whose write unit does not fit a journal.

(in-package :journal-checks)

(defun make-other-tree (work)
  "A compiler of its own, with targets that can be changed."
  (let ((folder (name-compiler-folder))
        (tree (join-path work "tree")))
    (copy-file (find-compiler) (join-path tree "build/ves"))
    (copy-folder (join-path folder "targets") (join-path tree "targets"))

    (dolist (part '("core" "stdlib" "chips" "boards"))
      (sb-posix:symlink (join-path folder part) (join-path tree part)))

    tree))

(defun write-wider-unit (tree)
  (let* ((path (join-path tree "targets/Linux/flash.ves"))
         (old "    unit: usize = 4 ")
         (lines (split-lines (read-text path))))
    (write-text path
                (write-lines
                 (loop for line in lines
                       collect (if (starts-with old line)
                                   (format nil "    unit: usize = 6 ~A" (subseq line (length old)))
                                   line))))))

(defun check-unit (work)
  (let ((tree (make-other-tree work))
        (project (join-path work "unit")))
    (write-wider-unit tree)
    (write-project project (write-lines '("type Settings: journal in flash version 1 {"
                                          "    limit: u8 = 0"
                                          "}")))

    (let ((made (run-deep (list (join-path tree "build/ves") "check" project))))
      (report-check "unit"
                    (not (null (find-match "V1802.* writes 6 bytes at once"
                                           (outcome-output made))))))))
