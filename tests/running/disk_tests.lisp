;;;; The disk of a PC and its start through UEFI, in ves run.

(defpackage :disk-tests
  (:use :cl :ves-base :checks :made-projects :parts))

(in-package :disk-tests)

(defun make-program ()
  (make-project "disk" (read-source "disk_starts") :board "QemuPC"))

(defun make-disk (name)
  (let ((path (join-path *work-folder* name)))
    (with-open-file (stream path :direction :output :element-type '(unsigned-byte 8))
      (write-sequence (make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 0)
                      stream))

    path))

(defun run-disk-program (folder &rest words)
  (run-program (list* (find-compiler) "run" folder words) :input "" :seconds 60))

(defun check-start (folder number &rest words)
  (let ((outcome (apply #'run-disk-program folder words)))
    (check-parts (outcome-output outcome) (format nil "start ~D" number))
    (check-same "its exit code" (outcome-code outcome) 5)))

(defun check-refusal (folder part &rest words)
  (let ((outcome (apply #'run-disk-program folder words)))
    (check-parts (outcome-errors outcome) part)
    (check-same "the exit code" (outcome-code outcome) 1)))

(defun needs-firmware ()
  "Leaves the part out when ves itself says that the firmware is missing."
  (let ((outcome (run-disk-program (make-program) "--uefi")))
    (when (contains "OVMF is not installed" (outcome-errors outcome))
      (skip-part "the firmware OVMF is not installed"))))

(defun test-a-disk-keeps-what-a-program-wrote ()
  (let ((folder (make-program))
        (disk (make-disk "one, two.img")))
    (check-start folder 1 "--disk" disk)
    (check-start folder 2 "--disk" disk)))

(defun test-a-program-starts-through-uefi ()
  (needs-firmware)

  (let ((folder (make-program))
        (disk (make-disk "firmware.img")))
    (check-start folder 1 "--uefi" "--disk" disk)
    (check-start folder 2 "--disk" disk "--uefi")))

(defun check-no-signs (what text)
  (check-that (format nil "~A has no raw signs" what) (not (find (code-char 27) text))))

(defun test-the-firmware-leaves-its-signs-out-of-a-pipe ()
  (needs-firmware)

  (let* ((folder (make-program))
         (disk (make-disk "signs.img"))
         (apart (run-disk-program folder "--uefi" "--disk" disk))
         (joined (run-in-folder folder "" "run" "--uefi" "--disk" disk)))
    (check-parts (outcome-output apart) "start 1")
    (check-no-signs "the output" (outcome-output apart))
    (check-parts (outcome-output joined) "start 2")
    (check-no-signs "the output with the errors" (outcome-output joined))))

(defun test-a-disk-that-is-not-there-is-named ()
  (let ((folder (make-program)))
    (check-refusal folder "--disk needs the path of a disk image" "--disk")
    (check-refusal folder
                   "there is no disk image and no folder at nothing.img"
                   "--disk" "nothing.img")))

(defun run-in-folder (folder input &rest words)
  (run-program (cons (find-compiler) words)
               :folder folder
               :input input
               :join-errors t
               :seconds 60))

(defun test-the-current-folder-counts-before-the-words-of-a-pc ()
  (let ((folder (make-program))
        (disk (make-disk "current.img")))
    (check-parts (outcome-output (run-in-folder folder "" "run" "--disk" disk)) "start 1")
    (check-parts (outcome-output (run-in-folder folder "" "run" "--disk"))
                 "--disk needs the path of a disk image")
    (needs-firmware)
    (check-parts (outcome-output (run-in-folder folder "" "run" "--uefi" "--disk" disk))
                 "start 2")))

(defun check-kernel-with-folder (kernel folder &rest words)
  "The kernel adds a line to boot.log and reads both, and the folder keeps the one it had."
  (let ((outcome (apply #'run-disk-program kernel "--disk" folder words)))
    (check-parts (outcome-output outcome) "boot.log has 23 bytes and tells of 2 starts")
    (check-same "its exit code" (outcome-code outcome) 0)
    (check-same "the file"
                (read-text (join-path folder "boot.log"))
                (format nil "started before~%"))))

(defun test-a-folder-is-a-disk-that-stays-as-it-is ()
  (let ((kernel (join-path *work-folder* "kernel"))
        (folder (join-path *work-folder* "files, two")))
    (copy-folder (project-path "examples/kernel_disk") kernel)
    (write-text (join-path folder "boot.log") (format nil "started before~%"))
    (check-kernel-with-folder kernel folder)
    (check-kernel-with-folder kernel folder)))
