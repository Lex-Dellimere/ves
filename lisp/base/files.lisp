;;;; Whole files: read, written, copied and compared. A path is a text without special characters.

(defpackage :ves-base/files
  (:use :cl :ves-base/buckets :ves-base/texts)
  (:export #:read-bytes #:read-text #:write-bytes #:write-text #:append-text #:copy-file
           #:delete-path #:has-same-bytes #:is-file #:is-folder #:make-folder #:folder-of
           #:call-on-path))

(in-package :ves-base/files)

(defun call-on-path (action path function)
  "Calls the function. A refusal of the system becomes a fault that names the action and the path."
  (handler-case (funcall function)
    (sb-posix:syscall-error (refusal)
      (error "cannot ~A ~A: ~A"
             action path (sb-int:strerror (sb-posix:syscall-errno refusal))))))

(defun find-mode (path)
  "The mode of what stands at the path, behind any links, or NIL."
  (handler-case (sb-posix:stat-mode (sb-posix:stat path))
    (sb-posix:syscall-error () nil)))

(defun is-file (path)
  (let ((mode (find-mode path)))
    (and mode (sb-posix:s-isreg mode))))

(defun is-folder (path)
  (let ((mode (find-mode path)))
    (and mode (sb-posix:s-isdir mode))))

(defun folder-of (path)
  "The path of the folder that holds this file or folder."
  (let ((place (position #\/ (string-right-trim "/" path) :from-end t)))
    (cond ((null place) ".")
          ((zerop place) "/")
          (t (subseq path 0 place)))))

(defun make-folder (path)
  "Makes the folder and those above it where they are missing. Returns the path."
  (unless (is-folder path)
    (make-folder (folder-of path))

    (handler-case (sb-posix:mkdir path #o777)
      (sb-posix:syscall-error (refusal)
        (unless (is-folder path)
          (error "cannot make the folder ~A: ~A"
                 path (sb-int:strerror (sb-posix:syscall-errno refusal)))))))

  path)

(defun call-with-descriptor (path flags function)
  (let ((descriptor (sb-posix:open path (logior flags #o2000000) #o666)))
    (unwind-protect (funcall function descriptor)
      (sb-posix:close descriptor))))

(defun read-to-end (descriptor)
  (let ((bucket (make-bucket-for (sb-posix:stat-size (sb-posix:fstat descriptor)))))
    (loop until (zerop (fill-bucket bucket descriptor)))

    (take-content bucket)))

(defun read-bytes (path)
  (call-on-path "read" path
                (lambda ()
                  (call-with-descriptor path sb-posix:o-rdonly #'read-to-end))))

(defun read-text (path)
  "Bytes that are no UTF-8 are a fault here. decode-text takes them."
  (let ((bytes (read-bytes path)))
    (handler-case (sb-ext:octets-to-string bytes :external-format :utf-8)
      (sb-int:character-decoding-error ()
        (error "~A is no UTF-8 text" path)))))

(defun write-to-end (descriptor bytes)
  (loop with end = (length bytes)
        with start = 0
        while (< start end)
        do (incf start (write-part descriptor bytes start end))))

(defun write-with-flags (path bytes flags)
  (make-folder (folder-of path))

  (call-on-path "write" path
                (lambda ()
                  (call-with-descriptor
                   path
                   (logior sb-posix:o-wronly sb-posix:o-creat flags)
                   (lambda (descriptor)
                     (write-to-end descriptor (coerce bytes 'bytes))))))

  path)

(defun write-bytes (path bytes)
  "Replaces the content, and makes missing folders. Returns the path."
  (write-with-flags path bytes sb-posix:o-trunc))

(defun write-text (path text)
  "Replaces the content, and makes missing folders. Returns the path."
  (write-bytes path (encode-text text)))

(defun append-text (path text)
  (write-with-flags path (encode-text text) sb-posix:o-append))

(defun copy-file (source target)
  "Copies the content and the right to run it, and makes missing folders. Returns the target."
  (write-bytes target (read-bytes source))
  (call-on-path "set the mode of" target
                (lambda ()
                  (sb-posix:chmod target (logand #o777 (find-mode source)))))

  target)

(defun delete-path (path)
  "Deletes a file, a link or an empty folder."
  (call-on-path "delete" path
                (lambda ()
                  (if (sb-posix:s-isdir (sb-posix:stat-mode (sb-posix:lstat path)))
                      (sb-posix:rmdir path)
                      (sb-posix:unlink path)))))

(defun has-same-bytes (one two)
  "Whether two files hold the same."
  (let ((one-bytes (read-bytes one))
        (two-bytes (read-bytes two)))
    (declare (type bytes one-bytes two-bytes))

    (and (= (length one-bytes) (length two-bytes))
         (not (mismatch one-bytes two-bytes)))))
