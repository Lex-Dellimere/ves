;;;; A view of /dev and /sys of its own, in which a test plays a board. The process has to run under
;;;; unshare, so nobody else sees what is mounted here.

(defpackage :private-view
  (:use :cl :ves-base :checks)
  (:export #:make-private-view #:mount-memory #:unmount #:is-there #:make-link))

(in-package :private-view)

(defparameter *all-users* "4294967295")
(defparameter *old-devices* "/mnt" "Where the devices of this computer stand in the view.")
(defparameter *devices* '("null" "zero" "urandom" "pts" "ptmx" "tty" "full" "shm"))

(defun check-is-inside ()
  "Outside of a view of its own the mounts would change this computer."
  (check-that "the process sees one user, as under unshare"
              (string/= (third (split-words (decode-text (read-bytes "/proc/self/uid_map"))))
                        *all-users*)))

(defun run-command (&rest words)
  (let ((outcome (run-program words :seconds 10)))
    (unless (has-succeeded outcome)
      (error "~{~A~^ ~} is refused: ~A" words (outcome-errors outcome)))))

(defun is-there (path)
  "Whether something has this name, also a link that leads nowhere."
  (handler-case (sb-posix:lstat path)
    (sb-posix:syscall-error () nil)))

(defun make-link (target path)
  "A second link with the same name is left out."
  (unless (is-there path)
    (sb-posix:symlink target path)))

(defun mount-memory (source folder size)
  "An empty file system of this size, such as 8m, which names the source as its device."
  (make-folder folder)
  (run-command "mount" "-t" "tmpfs" "-o" (format nil "size=~A" size) source folder))

(defun unmount (folder)
  "A folder that is no mount is left as it is."
  (run-program (list "umount" "-l" folder) :seconds 10))

(defun hide-devices ()
  (run-command "mount" "--rbind" "/dev" *old-devices*)
  (mount-memory "tmpfs" "/dev" "16m")

  (dolist (name *devices*)
    (make-link (join-path *old-devices* name) (join-path "/dev" name)))

  (make-folder "/dev/disk/by-label"))

(defun hide-class (folder name)
  "Puts an empty folder in the place of a class of devices."
  (let ((place (join-path folder name)))
    (make-folder place)
    (run-command "mount" "--bind" place (join-path "/sys/class" name))))

(defun make-private-view (folder)
  (check-is-inside)
  (hide-devices)
  (hide-class folder "tty")
  (hide-class folder "block"))
