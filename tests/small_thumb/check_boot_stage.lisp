;;;; Compares the boot stage of the RP2040 with its assembly text: check_boot_stage.lisp

;; VES is the compiler. A program for the board Pico has to begin with the bytes that GNU as makes of
;; boot_stage.s, zeros up to byte 252, and the checksum that the boot ROM works out.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(defpackage :boot-stage
  (:use :cl :ves-base))

(in-package :boot-stage)

(defconstant stage-size 256)
(defconstant polynomial #x04C11DB7)

(defun run-tool (&rest words)
  (let ((outcome (run-program words)))
    (unless (has-succeeded outcome)
      (error "~A fails: ~A" (first words) (outcome-errors outcome)))))

(defun assemble-stage (work)
  (let ((object (join-path work "stage.o"))
        (plain (join-path work "stage.bin")))
    (run-tool "arm-none-eabi-as" "-o" object (project-path "tests/small_thumb/boot_stage.s"))
    (run-tool "arm-none-eabi-objcopy" "-O" "binary" object plain)

    (read-bytes plain)))

(defun work-out-checksum (bytes)
  "The remainder of the whole message as one number, with its first 32 bits turned over."
  (let* ((message (reduce (lambda (number byte) (+ (ash number 8) byte)) bytes))
         (bits (* 8 (length bytes)))
         (rest-of-it (ash (logxor message (ash #xFFFFFFFF (- bits 32))) 32))
         (divisor (+ (ash 1 32) polynomial)))
    (loop for place from (+ bits 31) downto 32
          do (when (logbitp place rest-of-it)
               (setf rest-of-it (logxor rest-of-it (ash divisor (- place 32))))))

    rest-of-it))

(defun write-project (folder)
  (write-text (join-path folder "build.ves")
              "flash: Region = Region { start = 0x1000_0000, size = 2MiB }
sram: Region = Region { start = 0x2000_0000, size = 256KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = Pico,
    regions = [flash, sram],
    proof = Flow,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
")
  (write-text (join-path folder "src/main.ves")
              "reactor Main {
    on every 1s {
        Log::info(\"tick\")
    }
}
")
  (make-folder (join-path folder "build")))

(defun build-first-bytes (work)
  "What the UF2 file of a program puts into the first 256 bytes of the flash."
  (let ((folder (join-path work "project")))
    (write-project folder)
    (run-tool (find-compiler) folder)
    (subseq (read-bytes (join-path folder "build/program.uf2")) 32 (+ 32 stage-size))))

(defun main (&key words)
  (declare (ignore words))
  (with-work-folder (work)
    (let* ((code (assemble-stage work))
           (made (build-first-bytes work))
           (size (length code))
           (filled (subseq made size (- stage-size 4)))
           (held (loop for index below 4
                       sum (ash (aref made (+ index (- stage-size 4))) (* 8 index))))
           (tally (make-tally)))
      (flet ((note (is-right line)
               (if is-right (count-good tally line) (count-bad tally line))))
        (note (equalp (subseq made 0 size) code) "the code is that of boot_stage.s")
        (note (every #'zerop filled) "zeros stand behind the code")
        (note (= held (work-out-checksum (subseq made 0 (- stage-size 4))))
              "the checksum is that of the first 252 bytes"))

      (report-tally tally "things are right"))))

(run-driver #'main
            :about "Compares the boot stage of the RP2040 with its assembly text."
            :words "")
