;;;; Every driver of a crypto unit, and how the program that tests it is built.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :builds (merge-pathnames "../runs/builds.lisp" *load-truename*))

(defpackage :drivers
  (:use :cl :ves-base :builds)
  (:export #:driver-module #:driver-test #:find-driver #:list-driver-messages #:build-driver
           #:list-line-messages))

(in-package :drivers)

(defstruct driver
  "module drives a unit of a kind at an address. test is the program that asks it, ground says what
the program runs on, and marks holds more texts for its templates."
  name module kind address test ground (marks '()))

(defparameter *drivers*
  (list (make-driver :name "esp32_c6_sha" :module "ESP32C6SHA" :kind "SHA" :address #x60089000
                     :test "hashing" :ground :linux)
        (make-driver :name "esp32_c6_aes" :module "ESP32C6AES" :kind "AES" :address #x60088000
                     :test "sealing" :ground :linux)
        (make-driver :name "rp2350_sha" :module "RP2350SHA" :kind "SHA" :address #x400F8000
                     :test "holding" :ground :pico2)
        (make-driver :name "rp2350_noise" :module "RP2350Noise" :kind "TRNG" :address #x400F0000
                     :test "listening" :ground :pico2
                     :marks '(("MAILBOX_PLACE" . "0x400F_8000")))))

(defparameter *mailbox-places*
  '((:linux . "0x5FFF_F000")
    (:pico2 . "0x400F_0000"))
  "A Pico 2 wants a device that the chip has, so the mailbox takes the place of an unused unit.")

(defparameter *settings*
  '((:linux . "build: Project = Project {
    entry = \"src/main.ves\",
    target = LinuxRISCV32,
    image = Image { format = ELF },
    proof = Flow,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")
    (:pico2 . "flash: Region = Region { start = 0x1000_0000, size = 4MiB }

sram: Region = Region { start = 0x2000_0000, size = 520KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = Pico2,
    regions = [flash, sram],
    proof = Flow,
    faults = Restart { limit = 0, within = 1s, then = ResetBoard },
}
")))

(defun find-driver (name)
  (or (find name *drivers* :key #'driver-name :test #'string=)
      (error "no driver is named ~A" name)))

(defun find-settings (driver)
  (cdr (assoc (driver-ground driver) *settings*)))

(defun name-kind (driver)
  (format nil "~A::~A" (driver-module driver) (driver-kind driver)))

(defun list-marks (driver)
  "What each mark in a template stands for."
  (let ((kind (name-kind driver)))
    (append `(("USES" . ,(format nil "use Crypto::Units::~A" (driver-module driver)))
              ("PLACED" . ,(format nil "device_0_place: ~A at 0x~(~X~)" kind
                                   (driver-address driver)))
              ("OWNS" . ,(format nil "owns device_0: ~A = device_0_place" kind))
              ("PARAMETERS" . ,(format nil "change device_0: ~A," kind))
              ("DEVICES" . "device_0"))
            (driver-marks driver)
            `(("MAILBOX_PLACE" . ,(cdr (assoc (driver-ground driver) *mailbox-places*)))
              ("UNIT" . ,(driver-module driver))
              ("KIND" . ,(driver-kind driver))))))

(defun fill-template (name driver)
  (loop with text = (read-text (test-path "units/programs" (format nil "~A.ves" name)))
        for (mark . value) in (list-marks driver)
        do (setf text (replace-text text mark value))
        finally (return text)))

(defun make-project (title settings)
  "An empty project in the work folder, and its path."
  (let ((folder (work-path "units" title)))
    (make-empty-folder folder)
    (make-folder (join-path folder "build"))
    (write-text (join-path folder "build.ves") settings)

    folder))

(defun lay-out-project (driver carrier proof)
  "The project with the test program of a driver. The carrier brings the questions to it."
  (let ((folder (make-project (format nil "~A_~A_~A" (driver-name driver) carrier proof)
                              (replace-once (find-settings driver)
                                            "proof = Flow"
                                            (format nil "proof = ~A" proof)))))
    (loop for (template . file) in `((,(if (string= carrier "reading")
                                           "linux_main"
                                           "chip_main")
                                      . "main")
                                     (,carrier . ,carrier)
                                     ("asked" . "asked")
                                     (,(driver-test driver) . "tested"))
          do (write-text (join-path folder "src" (format nil "~A.ves" file))
                         (fill-template template driver)))

    folder))

(defun list-driver-messages (name carrier proof)
  "What the compiler says about the test program at a proof level."
  (nth-value 1 (compile-folder (lay-out-project (find-driver name) carrier proof))))

(defun build-driver (name carrier)
  "The path of the test program of a driver."
  (multiple-value-bind (program messages)
      (compile-folder (lay-out-project (find-driver name) carrier "Flow"))
    (or program
        (error "~A does not build:~%~A" name messages))))

(defun list-line-messages (name title lines)
  "What the compiler says about a few lines that use the unit of a driver."
  (let* ((driver (find-driver name))
         (kind (name-kind driver))
         (folder (make-project (format nil "~A_~A" name (substitute #\_ #\Space title))
                               (find-settings driver))))
    (write-text (join-path folder "src/main.ves")
                (format nil "use Crypto::Units::~A~2%placed: ~A at 0x~(~X~)~2%~
                             reactor Main {~%    owns device: ~A = placed~2%    on start {~%~
                             ~{        ~A~%~}    }~%}~%"
                        (driver-module driver) kind (driver-address driver) kind
                        (loop for line in lines
                              collect (replace-text line "UNIT" (driver-module driver)))))

    (nth-value 1 (compile-folder folder))))

(provide :drivers)
