;;;; Puts a program for Linux on RISC-V into the memory of an ESP32-C6 in Espressif's emulator.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :builds (merge-pathnames "../runs/builds.lisp" *load-truename*))
(require :elf (merge-pathnames "elf.lisp" *load-truename*))

(defpackage :esp
  (:use :cl :octets :elf)
  (:import-from :builds #:test-path)
  (:import-from :ves-base #:run-program #:has-succeeded #:outcome-errors #:join-path #:write-bytes
                #:read-bytes)
  (:export #:+linked+ #:+program-home+ #:+start-home+ #:+stack-end+
           #:list-emulator-words #:find-start-code))

(in-package :esp)

(defconstant +linked+ #x400000
  "The address that the compiler gives a program for Linux.")

(defconstant +program-home+ #x40800000)
(defconstant +start-home+ #x40878000)
(defconstant +stack-end+ #x40878000)

(defconstant +page+ #x1000)
(defconstant +load-upper+ #x37
  "The instruction lui, which holds the page of an address.")

(defparameter *emulator*
  (join-path (sb-ext:native-namestring (user-homedir-pathname))
             ".local/opt/esp-qemu/bin/qemu-system-riscv32"))

(defun find-last-page (segments)
  (1+ (floor (loop for segment in segments
                   maximize (+ (segment-address segment) (segment-size segment)))
             +page+)))

(defun move-word (word last-page)
  "The instruction with the page of its new address, if it holds a page of the program."
  (if (and (= (ldb (byte 7 0) word) +load-upper+)
           (<= (floor +linked+ +page+) (ash word -12) last-page))
      (ldb (byte 32 0) (+ word (- +program-home+ +linked+)))
      word))

(defun move-code (octets first end last-page)
  "The bytes with every address in the instructions from first to end moved."
  (loop with moved = (copy-seq octets)
        with place = first
        while (< place end)
        do (let ((word (read-little (subseq moved place (min (+ place 4) (length moved))))))
             (when (<= (+ place 4) (length moved))
               (replace moved (write-little (move-word word last-page) 4) :start1 place))

             (incf place (if (= (ldb (byte 2 0) word) 3) 4 2)))
        finally (return moved)))

(defun move-segment (segment low high last-page)
  "The new address and all bytes of a part. The code of the program lies from low to high."
  (let* ((address (segment-address segment))
         (octets (segment-octets segment))
         (first (if (<= address low) (- low address) (length octets)))
         (end (min (length octets) (- high address))))
    (cons (+ (- address +linked+) +program-home+)
          (join-octets (move-code octets first end last-page)
                       (make-octets (- (segment-size segment) (length octets)))))))

(defun move-program (image)
  "Pairs of an address in the memory of the chip and the bytes for it."
  (multiple-value-bind (low high) (find-code-range image)
    (loop with segments = (list-segments image)
          for segment in segments
          collect (move-segment segment low high (find-last-page segments)))))

(defun find-start-code (folder)
  (join-path folder "start.elf"))

(defun assemble-start-code (entry folder)
  "The code that sets up the stack and answers the system calls."
  (let ((outcome (run-program (list "riscv64-unknown-elf-gcc" "-march=rv32imc_zicsr"
                                    "-mabi=ilp32" "-nostdlib"
                                    (format nil "-DENTRY=0x~X" entry)
                                    (format nil "-DSTACK_END=0x~X" +stack-end+)
                                    (format nil "-Wl,-Ttext=0x~X,-estart,--build-id=none"
                                            +start-home+)
                                    "-o" (find-start-code folder)
                                    (test-path "units/esp_start.S")))))
    (unless (has-succeeded outcome)
      (error "the start code does not assemble:~%~A" (outcome-errors outcome)))

    (find-start-code folder)))

(defun list-loader-words (image folder)
  "Hands each part of the program to the emulator in a file."
  (loop for (address . octets) in (move-program image)
        for index from 0
        for path = (join-path folder (format nil "part~D" index))
        when (plusp (length octets))
          do (write-bytes path octets)
          and append (list "-device"
                           (format nil "loader,file=~A,addr=0x~X,force-raw=on" path address))))

(defun list-emulator-words (program folder)
  "The command that starts the emulator with a program. Its files go into the folder."
  (let* ((image (read-bytes program))
         (entry (+ (- (find-entry image) +linked+) +program-home+)))
    (append (list *emulator* "-M" "esp32c6" "-display" "none" "-serial" "null" "-monitor" "none"
                  "-semihosting-config" "enable=on,target=native")
            (list-loader-words image folder)
            (list "-device" (format nil "loader,file=~A,cpu-num=0"
                                    (assemble-start-code entry folder))))))

(provide :esp)
