#!/usr/bin/env -S sbcl --script
;;;; Stands for udisksctl: notes how it was called, and asks the played board to mount its drive.

(defparameter *folder* (merge-pathnames "../" (directory-namestring *load-truename*)))

(defun write-line-to (name line)
  (with-open-file (stream (merge-pathnames name *folder*)
                          :direction :output :if-exists :supersede)
    (write-line line stream)))

(write-line-to "asked" (format nil "~{~A~^ ~}" (rest sb-ext:*posix-argv*)))
(write-line-to "please_mount" "")
(sleep 0.3)
