;;;; Starts a command of the simulator for a script of this folder. The loaded simulator is kept as
;;;; an image under build/simulator, which is made again after a change.

(defpackage :start
  (:use :cl)
  (:export #:start-command #:find-image #:delete-left-drafts))

(in-package :start)

(defparameter *folder* (make-pathname :name nil :type nil :defaults (truename *load-truename*)))
(defparameter *heap-size* "4GB")

(defun find-newest-date ()
  "The date of the last change to a file that the image is made of."
  (loop for pattern in '("*.lisp" "*.asd" "*.txt")
        maximize (loop for path in (directory (merge-pathnames pattern *folder*))
                       maximize (file-write-date path))))

(defun name-image ()
  "An image with this date in its name was begun after the last change."
  (merge-pathnames (format nil "../../../build/simulator/~A-~D.core"
                           (substitute #\- #\. (lisp-implementation-version))
                           (find-newest-date))
                   *folder*))

(defun name-draft (image)
  "A name of its own for each process, since several may make the image at the same time."
  (make-pathname :type (format nil "draft-~D" (sb-unix:unix-getpid)) :defaults image))

(defun make-image (image)
  (let* ((draft (sb-ext:native-namestring (name-draft image)))
         (maker (sb-ext:native-namestring (merge-pathnames "make_image.lisp" *folder*)))
         (process (sb-ext:run-program sb-ext:*runtime-pathname* (list "--script" maker draft)
                                      :output nil :error *error-output*)))
    (unless (zerop (sb-ext:process-exit-code process))
      (ignore-errors (delete-file draft))
      (format *error-output* "the simulator does not load~%")
      (sb-ext:exit :code 1 :abort t))

    (rename-file draft (sb-ext:native-namestring image))))

(defun find-maker (path)
  "The number of the process that makes a draft, or NIL for another file."
  (let ((type (or (pathname-type path) ""))
        (start (length "draft-")))
    (when (and (> (length type) start) (string= type "draft-" :end1 start))
      (parse-integer type :start start :junk-allowed t))))

(defun is-running (process)
  (probe-file (format nil "/proc/~D/" process)))

(defun delete-left-drafts (image)
  "Deletes the drafts whose makers were stopped before their end."
  (dolist (path (directory (make-pathname :name :wild :type :wild :defaults image)))
    (let ((maker (find-maker path)))
      (when (and maker (not (is-running maker)))
        (ignore-errors (delete-file path))))))

(defun delete-older-images (image)
  (dolist (path (directory (make-pathname :name :wild :type "core" :defaults image)))
    (when (< (file-write-date path) (file-write-date image))
      (ignore-errors (delete-file path)))))

(defun find-image ()
  (let ((image (name-image)))
    (unless (probe-file image)
      (ensure-directories-exist image)
      (delete-left-drafts image)
      (make-image image)
      (delete-older-images image))

    (sb-ext:native-namestring (truename image))))

(defun replace-process (program words)
  "Runs a program in the place of this one, with its number, parent and open files."
  (let ((list (sb-alien:make-alien sb-alien:c-string (1+ (length words)))))
    (loop for word in words
          for index from 0
          do (setf (sb-alien:deref list index) word))

    (setf (sb-alien:deref list (length words)) nil)

    (sb-alien:alien-funcall
     (sb-alien:extern-alien "execv" (function sb-alien:int
                                              sb-alien:c-string
                                              (* sb-alien:c-string)))
     program
     list)
    (error "~A does not start" program)))

(defun start-command (name)
  "Runs a command with the words behind the script. It does not come back."
  (replace-process (sb-ext:native-namestring sb-ext:*runtime-pathname*)
                   (list* "sbcl"
                          "--core" (find-image)
                          "--dynamic-space-size" *heap-size*
                          "--noinform"
                          "--end-runtime-options"
                          name
                          (rest sb-ext:*posix-argv*))))
