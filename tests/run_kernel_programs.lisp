;;;; Runs programs of users in examples/kernel_programs, also ones that try to break the kernel.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-kernel-programs
  (:use :cl :ves-base :ves-tests))

(in-package :run-kernel-programs)

(defparameter *example* "examples/kernel_programs")

(defparameter *code-place* #x400000)

(defparameter *firmware*
  '("/usr/share/OVMF/OVMF_CODE_4M.fd" "/usr/share/OVMF/OVMF_VARS_4M.fd"))

(defstruct attack
  "A program in the place of break: its machine code, and what the kernel says of it. The kernel
starts from the disk by UEFI, or from QEMU."
  name
  code
  wanted
  starts-from-disk)

(defun name-exception (number)
  (format nil "the program broke a rule: exception ~D at " number))

(defun name-end (code)
  (format nil "the program ended with ~D" code))

(defparameter *too-long* "the program took too long")

(defparameter *kept-registers*
  (concatenate 'string
               "BB11000000 BD22000000 41BC33000000 41BF44000000 BA55000000 660F6EDA"
               "B900004000 FFC9 75FC"
               "83FB11 751E 83FD22 7519 4183FC33 7513 4183FF44 750D 660F7EDF 83FF55 7504"
               "31FF EB05 BF01000000 B8E7000000 0F05"))

(defparameter *attacks*
  (loop for (name code wanted)
          in `(("turns interrupts off" "FA" ,(name-exception 13))
               ("stops the core" "F4" ,(name-exception 13))
               ("reads the map" "0F20D8" ,(name-exception 13))
               ("reads a model register" "B9800000C0 0F32" ,(name-exception 13))
               ("writes a port" "B0FE E664" ,(name-exception 13))
               ("rings the clock itself" "CD37" ,(name-exception 13))
               ("asks for a fault of a page" "CD0E" ,(name-exception 13))
               ("jumps outside all addresses" "48B80000000000000080 FFE0" ,(name-exception 13))
               ("swaps the base" "0F01F8" ,(name-exception 13))
               ("writes the base" "F3480FAED8" ,(name-exception 6))
               ("has no such instruction" "0F0B" ,(name-exception 6))
               ("divides by zero" "31C9 F7F1" ,(name-exception 0))
               ("reads the kernel" "488B042500000002" ,(name-exception 14))
               ("runs the kernel" "B800000002 FFE0" ,(name-exception 14))
               ("writes its own code" "C6042500004000 00" ,(name-exception 14))
               ("runs its stack" "4889E0 FFE0" ,(name-exception 14))
               ("reads page 0" "31C0 8B00" ,(name-exception 14))
               ("fills its stack" "50 EBFD" ,(name-exception 14))
               ("gives a pointer into the kernel"
                "B801000000 BF01000000 BE00004002 BA10000000 0F05 89C7 F7DF B8E7000000 0F05"
                ,(name-end 14))
               ("gives a pointer and a size without end"
                "B801000000 BF01000000 48C7C6F0FFFFFF 48C7C2FFFFFFFF 0F05 89C7 F7DF B8E7000000 0F05"
                ,(name-end 14))
               ("makes a call that is not there"
                "B80F270000 0F05 89C7 F7DF B8E7000000 0F05"
                ,(name-end 38))
               ("asks with strange flags and no stack"
                "9C 810C2400740400 9D 31E4 B80F270000 0F05 BF05000000 B8E7000000 0F05"
                ,(name-end 5))
               ("waits without a stack" "31E4 EBFE" ,*too-long*)
               ("waits with the direction and the trap of numbers turned"
                "FD 6A00 0FAE1424 EBFE"
                ,*too-long*)
               ("finds its registers again" ,*kept-registers* ,(name-end 0)))
        collect (make-attack :name name :code (remove #\Space code) :wanted wanted)))

(defun list-little-bytes (number count)
  (loop for index below count
        collect (ldb (byte 8 (* 8 index)) number)))

(defun list-code-bytes (code)
  (loop for start from 0 below (length code) by 2
        collect (parse-integer code :start start :end (+ start 2) :radix 16)))

(defun make-program-file (code)
  "An ELF file with one part, which holds its own head and the machine code behind it."
  (let* ((bytes (list-code-bytes code))
         (head-size 120)
         (size (+ head-size (length bytes))))
    (flet ((fields (&rest pairs)
             (loop for (number count) on pairs by #'cddr
                   append (list-little-bytes number count))))
      (coerce (append (list #x7F #x45 #x4C #x46 2 1 1 0) (fields 0 8)
                      (fields 2 2 62 2 1 4 (+ *code-place* head-size) 8 64 8 0 8)
                      (fields 0 4 64 2 56 2 1 2 0 2 0 2 0 2)
                      (fields 1 4 5 4 0 8 *code-place* 8 *code-place* 8 size 8 size 8 #x1000 8)
                      bytes)
              '(vector (unsigned-byte 8))))))

(defun list-start-words (attack kernel)
  (if (attack-starts-from-disk attack)
      (destructuring-bind (code values) *firmware*
        (list "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" code)
              "-drive" (format nil "if=pflash,format=raw,snapshot=on,file=~A" values)))
      (list "-icount" "shift=3,sleep=off" "-kernel" kernel)))

(defun list-machine-words (attack kernel disk)
  (append (list "qemu-system-x86_64" "-M" "pc" "-cpu" "max" "-net" "none" "-display" "none"
                "-monitor" "none" "-serial" "stdio" "-no-reboot"
                "-device" "isa-debug-exit,iobase=0xf4,iosize=4"
                "-drive" (format nil "if=ide,format=raw,file=fat:rw:~A" disk))
          (list-start-words attack kernel)))

(defun list-wanted-lines (second-line)
  (list "the kernel has its map and its disk"
        "Hello from a program of a user."
        (name-end 0)
        second-line
        "I count for ever."
        *too-long*
        "the kernel is still here"))

(defun find-missing-line (printed wanted)
  "The first line that does not come behind the ones before it, or NIL."
  (loop with start = 0
        for line in wanted
        for place = (search line printed :start2 start)
        do (if place
               (setf start (+ place (length line)))
               (return line))))

(defun run-kernel (attack kernel disk)
  (let* ((outcome (run-program (list-machine-words attack kernel disk)
                               :join-errors t
                               :seconds 40))
         (printed (remove #\Return (outcome-output outcome)))
         (missing (find-missing-line printed (list-wanted-lines (attack-wanted attack)))))
    (cond (missing (format nil "does not say: ~A~%~A" missing printed))
          ((not (has-succeeded outcome))
           (format nil "ends with ~A" (find-shell-code outcome))))))

(defun build-part (compiler work part)
  (let ((folder (join-path work (replace-text part "/" "_"))))
    (copy-folder (project-path *example* part) folder)

    (let ((built (build-project compiler folder :seconds 60)))
      (unless (has-succeeded built)
        (error "~A does not build: ~A" part (join-first-lines (outcome-errors built) 3))))

    (join-path folder "build/program")))

(defun make-disk (work number programs)
  "A folder that QEMU shows as a disk, with a file for each pair of a name and a program."
  (let ((disk (join-path work (format nil "disk_~D" number))))
    (make-folder disk)

    (loop for (name . program) in programs
          do (copy-file program (join-path disk name)))

    disk))

(defun check-attack (attack number work kernel programs)
  (let ((disk (make-disk work number programs)))
    (when (attack-code attack)
      (write-bytes (join-path disk "break") (make-program-file (attack-code attack))))

    (when (attack-starts-from-disk attack)
      (copy-file (concatenate 'string kernel ".efi") (join-path disk "EFI/BOOT/BOOTX64.EFI")))

    (run-kernel attack kernel disk)))

(defun main ()
  (with-work-folder (work)
    (let* ((compiler (find-compiler))
           (kernel (build-part compiler work "."))
           (programs (loop for name in '("hello" "break" "count")
                           collect (cons name
                                         (build-part compiler work
                                                     (format nil "programs/~A" name)))))
           (attacks (list* (make-attack :name "writes the kernel" :wanted (name-exception 14))
                           (make-attack :name "writes the kernel that UEFI started"
                                        :wanted (name-exception 14)
                                        :starts-from-disk t)
                           *attacks*)))
      (report-tally (check-all (lambda (attack)
                                 (check-attack attack (position attack attacks) work kernel
                                               programs))
                               attacks
                               :name #'attack-name
                               :jobs 4)
                    "programs leave the kernel whole"))))

(run-driver #'main :about "Runs programs of users in the kernel of examples/kernel_programs.")
