;;;; Folders: what stands in them, whole trees, and work folders that go away.

(defpackage :ves-base/folders
  (:use :cl :ves-base/files :ves-base/texts)
  (:export #:join-path #:base-name #:match-name #:list-names #:list-files #:list-folders
           #:copy-folder #:delete-folder #:make-work-folder))

(in-package :ves-base/folders)

(defun join-path (first &rest parts)
  "The parts with a slash between them. A part that starts with a slash starts over, as in a shell."
  (reduce (lambda (path part)
            (cond ((starts-with "/" part) part)
                  ((ends-with "/" path) (concatenate 'string path part))
                  (t (concatenate 'string path "/" part))))
          parts
          :initial-value first))

(defun base-name (path &optional (ending ""))
  "The last part of the path, without the ending if it has it."
  (let* ((trimmed (string-right-trim "/" path))
         (place (position #\/ trimmed :from-end t)))
    (cut-ending ending (subseq trimmed (if place (1+ place) 0)))))

(defun match-name (pattern name)
  "In a pattern * stands for any characters, also none, and ? for one."
  (cond ((string= pattern "") (string= name ""))
        ((char= (char pattern 0) #\*)
         (loop for start from 0 to (length name)
               thereis (match-name (subseq pattern 1) (subseq name start))))
        ((string= name "") nil)
        ((or (char= (char pattern 0) #\?) (char= (char pattern 0) (char name 0)))
         (match-name (subseq pattern 1) (subseq name 1)))))

(defun list-names (folder)
  "All that stands in the folder, in no order."
  (let ((stream (call-on-path "list" folder
                              (lambda ()
                                (sb-posix:opendir folder)))))
    (unwind-protect
         (loop for entry = (sb-posix:readdir stream)
               until (sb-alien:null-alien entry)
               for name = (sb-posix:dirent-name entry)
               unless (member name '("." "..") :test #'string=)
                 collect name)
      (sb-posix:closedir stream))))

(defun list-below (folder prefix is-deep)
  "All names in the folder, and with is-deep those below, each as a path from the folder."
  (loop for name in (list-names folder)
        for path = (concatenate 'string prefix name)
        for inner = (join-path folder name)
        collect path
        when (and is-deep (is-folder inner))
          append (list-below inner (concatenate 'string path "/") t)))

(defun list-matching (folder pattern is-deep is-wanted)
  (sort (loop for path in (list-below folder "" is-deep)
              when (and (match-name pattern (base-name path))
                        (funcall is-wanted (join-path folder path)))
                collect path)
        #'string<))

(defun list-files (folder &key (pattern "*") is-deep)
  "Sorted paths from the folder on. The pattern is for the name, and is-deep takes folders below."
  (list-matching folder pattern is-deep #'is-file))

(defun list-folders (folder &key (pattern "*") is-deep)
  "Sorted paths from the folder on. The pattern is for the name, and is-deep takes folders below."
  (list-matching folder pattern is-deep #'is-folder))

(defun copy-folder (source target &key except)
  "Copies the tree into the target, which may exist, without names that match a pattern in except."
  (make-folder target)

  (dolist (name (list-names source))
    (let ((from (join-path source name))
          (to (join-path target name)))
      (cond ((some (lambda (pattern) (match-name pattern name)) except))
            ((is-folder from) (copy-folder from to :except except))
            (t (copy-file from to)))))

  target)

(defun is-inner-folder (path)
  "Whether it is a folder itself, and no link to one."
  (sb-posix:s-isdir (sb-posix:stat-mode (sb-posix:lstat path))))

(defun delete-folder (folder)
  "Deletes the folder and all in it. Links go, and what they point at stays."
  (dolist (name (list-names folder))
    (let ((path (join-path folder name)))
      (if (is-inner-folder path)
          (delete-folder path)
          (delete-path path))))

  (delete-path folder))

(defun make-work-folder (parent)
  "A folder with a name of its own in the parent."
  (make-folder parent)

  (call-on-path "make a work folder in" parent
                (lambda ()
                  (values (sb-posix:mkdtemp (join-path parent "run_XXXXXX"))))))
