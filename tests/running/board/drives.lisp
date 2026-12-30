;;;; The USB drive that a chip shows while it waits in its loader.

(defpackage :drives
  (:use :cl :ves-base :private-view)
  (:export #:*info* #:*label* #:list-small-options #:drive #:drive-device #:drive-place
           #:show-drive #:mount-drive #:hide-drive))

(in-package :drives)

(defparameter *label* "RP2350")

(defparameter *info*
  (format nil "~{~A~C~C~}"
          (loop for line in '("UF2 Bootloader v1.0"
                              "Model: Raspberry Pi RP2350"
                              "Board-ID: RP2350")
                append (list line #\Return #\Newline)))
  "What stands in INFO_UF2.TXT on the drive.")

(defun list-small-options ()
  "What show-drive has to say for the drive of a Pico."
  (list :label "RPI-RP2"
        :place "media/RPI-RP2"
        :model "RP2"
        :info (replace-text *info* "RP2350" "RPI-RP2")))

(defstruct drive
  "Device is a name such as sdz, and place the folder where the drive is mounted."
  device
  label
  place
  info
  size)

(defun name-partition (drive)
  (format nil "~A1" (drive-device drive)))

(defun name-label-link (drive)
  (join-path "/dev/disk/by-label" (drive-label drive)))

(defun describe-disk (folder drive model)
  "Writes what Linux tells of a disk under /sys."
  (let* ((partition (name-partition drive))
         (disk (join-path folder "devices" (drive-device drive))))
    (make-folder (join-path disk partition))
    (write-text (join-path disk "device/model") (format nil "~A          ~%" model))
    (make-link (join-path disk partition) (join-path "/sys/class/block" partition))))

(defun mount-drive (drive)
  (mount-memory (join-path "/dev" (name-partition drive)) (drive-place drive) (drive-size drive))
  (write-text (join-path (drive-place drive) "INFO_UF2.TXT") (drive-info drive)))

(defun show-drive (folder &key (device "sdz") (place "media/RP2350") (info *info*)
                            (label *label*) (model *label*) (size "8m") (is-mounted t))
  "Gives the drive. Its place is a path below the folder."
  (let ((drive (make-drive :device device
                           :label label
                           :place (join-path folder place)
                           :info info
                           :size size)))
    (describe-disk folder drive model)
    (write-text (join-path "/dev" (name-partition drive)) "")

    (unless (string= model "Cruzer Blade")
      (make-link (format nil "../../~A" (name-partition drive)) (name-label-link drive)))

    (when is-mounted
      (mount-drive drive))

    drive))

(defun hide-drive (drive)
  (delete-path (join-path "/dev" (name-partition drive)))

  (when (is-there (name-label-link drive))
    (delete-path (name-label-link drive)))

  (unmount (drive-place drive)))
