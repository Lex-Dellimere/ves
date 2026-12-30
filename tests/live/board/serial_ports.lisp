;;;; The serial port that a program of ours shows at the USB cable.

(defpackage :serial-ports
  (:use :cl :ves-base :private-view)
  (:import-from :descriptors #:open-raw-line #:read-waiting #:write-fully)
  (:export #:port #:show-port #:hide-port #:read-port #:write-port #:read-speed))

(in-package :serial-ports)

(defconstant +most+ 4096)

(defstruct port
  "Descriptor is the end of the line that the board holds, and entry its folder below /sys."
  name
  descriptor
  entry)

(defun describe-device (folder name maker product product-name)
  "Writes what Linux tells of a device at the cable, and gives the folder of its first interface."
  (let ((device (join-path folder "devices" (format nil "usb_~A" name))))
    (loop for (word value) in `(("idVendor" "2e8a")
                                ("idProduct" ,product)
                                ("manufacturer" ,maker)
                                ("product" ,product-name))
          do (write-text (join-path device word) (format nil "~A~%" value)))

    (make-folder (join-path device "1-1:1.0"))

    (join-path device "1-1:1.0")))

(defun find-line-path (descriptor)
  (sb-posix:readlink (format nil "/proc/self/fd/~D" descriptor)))

(defun open-line (name)
  "Puts one end of a new line at /dev and gives the other."
  (multiple-value-bind (near far) (open-raw-line)
    (make-link (find-line-path far) (join-path "/dev" name))
    (sb-posix:close far)

    near))

(defun show-port (folder &key (maker "Ves") (product "0009") (product-name "Pico2")
                           (name "ttyACM0"))
  (let ((interface (describe-device folder name maker product product-name))
        (entry (join-path folder "tty" name)))
    (make-folder entry)
    (make-link interface (join-path entry "device"))

    (make-port :name name :descriptor (open-line name) :entry entry)))

(defun hide-port (port)
  (delete-path (join-path "/dev" (port-name port)))
  (delete-folder (port-entry port))
  (sb-posix:close (port-descriptor port)))

(defun read-port (port)
  "The bytes that wait, or NIL. Linux refuses a read while nobody holds the other end."
  (handler-case (read-waiting (port-descriptor port) +most+)
    (sb-posix:syscall-error () nil)))

(defun write-port (port bytes)
  (write-fully (port-descriptor port) bytes))

(defun read-speed (port)
  "The speed that a program has set at the other end, as Linux writes it, such as sb-posix:b1200."
  (sb-posix:cfgetospeed (sb-posix:tcgetattr (port-descriptor port))))
