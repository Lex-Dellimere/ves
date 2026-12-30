;;;; A Linux kernel in QEMU, with a first disk that holds busybox and the drivers for FAT.

(in-package :card-tests)

(defparameter *kernel-drivers*
  '("fs/fat/fat" "fs/fat/vfat" "fs/nls/nls_cp437" "fs/nls/nls_ascii" "drivers/block/loop"))

(defparameter *busybox-commands*
  '("sh" "mount" "umount" "insmod" "cat" "md5sum" "mkdir" "rm" "mv" "seq" "gzip" "base64"
    "poweroff" "echo"))

(defun find-kernel-release ()
  "The release that runs here, or the last one installed, since a container runs a foreign kernel."
  (let ((running (first (split-lines (decode-text (run-checked '("uname" "-r"))))))
        (installed (loop for path in (list-files "/boot" :pattern "vmlinuz-*")
                         collect (subseq (base-name path) (length "vmlinuz-")))))
    (cond ((member running installed :test #'string=) running)
          (installed (first (last installed)))
          (t (error "no Linux kernel is installed in /boot")))))

(defun find-libraries (program)
  "Gives the paths of the libraries that a program loads."
  (loop for word in (split-words (decode-text (run-checked (list "ldd" program))))
        when (starts-with "/" word)
          collect word))

(defun copy-busybox (disk)
  "Puts busybox, its libraries and a link for each command on the disk."
  (let ((busybox (find-program "busybox")))
    (copy-file busybox (join-path disk "bin/busybox"))

    (dolist (library (find-libraries busybox))
      (copy-file library (join-text disk library)))

    (dolist (command *busybox-commands*)
      (run-checked (list "ln" "-s" "busybox" (join-path disk "bin" command))))))

(defun copy-kernel-drivers (disk)
  (loop with modules = (join-path "/lib/modules" (find-kernel-release) "kernel")
        for driver in *kernel-drivers*
        for packed = (join-text (join-path modules driver) ".ko.xz")
        do (write-bytes (join-text (join-path disk (base-name driver)) ".ko")
                        (run-checked (list "xz" "-dc" packed)))))

(defun fill-disk (disk more)
  "Puts all that the kernel needs into the folder that becomes its first disk."
  (dolist (name '("bin" "dev" "proc"))
    (make-folder (join-path disk name)))

  (copy-busybox disk)
  (copy-kernel-drivers disk)
  (write-bytes (join-path disk "more") more)
  (copy-file (project-path "tests/fat/machines/kernel_init.sh") (join-path disk "init"))
  (run-checked (list "chmod" "755" (join-path disk "init"))))

(defun pack-disk (disk folder)
  "Packs the folder as the kernel wants its first disk, and gives the path."
  (let ((names (run-checked '("find" "." "-mindepth" "1") :folder disk)))
    (write-bytes (join-path folder "disk")
                 (run-checked '("cpio" "--quiet" "-o" "-H" "newc") :input names :folder disk))))

(defun boot-kernel (disk folder)
  "Runs the kernel. Gives the text that it printed and the one that it sent back."
  (let ((printed (join-path folder "printed"))
        (sent (join-path folder "sent")))
    (run-checked (list "qemu-system-x86_64"
                       "-m" "512" "-display" "none" "-no-reboot" "-monitor" "none"
                       "-kernel" (join-text "/boot/vmlinuz-" (find-kernel-release))
                       "-initrd" (pack-disk disk folder)
                       "-append" "console=ttyS0 quiet panic=-1"
                       "-serial" (join-text "file:" printed)
                       "-serial" (join-text "file:" sent))
                 :seconds 400)

    (values (decode-text (read-bytes printed)) (decode-text (read-bytes sent)))))

(defun unpack-images (sent)
  "Gives the images out of the text that came back, in which each ends with a #."
  (loop for part in (butlast (split-text sent "#"))
        for packed = (run-checked '("base64" "-di") :input part)
        collect (run-checked '("gzip" "-dc") :input packed)))
