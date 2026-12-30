;;;; What the simulated Raspberry Pi Pico refuses: sbcl --script rp2040_tests.lisp

;; A program for the Pico is built once. Each test changes its bytes in the flash and looks at what
;; the chip says.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "load_simulator.lisp" *load-truename*))

(defpackage :rp2040-tests
  (:use :cl :ves-base)
  (:shadowing-import-from :pico2 #:start-program)
  (:import-from :chip-state
                #:chip-memory #:memory-flash #:chip-history #:history-notes #:history-pin-changes)
  (:import-from :core-state #:run-stopped #:stop-reason)
  (:import-from :octets #:write-little #:read-little)
  (:import-from :uf2-image #:load-uf2)
  (:import-from :rp2040 #:make-pico)
  (:import-from :pico2 #:make-pico2 #:run-to))

(in-package :rp2040-tests)

(defconstant +vectors+ 256)

(defun build-program (name folder)
  "The path of the UF2 file of an example."
  (let ((copy (join-path folder name)))
    (copy-folder (project-path "examples/pico" name) copy :except '("build"))

    (let ((outcome (run-program (list (find-compiler) "build" copy) :seconds 60)))
      (unless (has-succeeded outcome)
        (error "~A does not build: ~A" name (outcome-errors outcome))))

    (join-path copy "build/program.uf2")))

(defun find-flash (chip)
  (memory-flash (chip-memory chip)))

(defun run-changed (path change &key has-no-quad)
  "Runs a program for a tenth of a second after a change of its flash. Gives why the chip stopped,
or what it noted first, and the chip."
  (let ((chip (make-pico :has-no-quad has-no-quad)))
    (handler-case (progn
                    (load-uf2 chip path)
                    (funcall change (find-flash chip))
                    (start-program chip)

                    (let ((reason (run-to chip 0.1d0))
                          (notes (history-notes (chip-history chip))))
                      (values (or (and (plusp (length notes)) (cdr (aref notes 0))) reason "")
                              chip)))
      (run-stopped (stop)
        (values (stop-reason stop) chip)))))

(defun wants-text (wanted said)
  "NIL when a text holds the other, or what is wrong."
  (unless (contains wanted said)
    (format nil "wanted ~S, and the chip says ~S" wanted said)))

(defun put-code (halves)
  "A change that puts instructions at the place where the program starts."
  (lambda (flash)
    (let ((place (logandc2 (- (read-little flash (+ +vectors+ 4) 4) #x10000000) 1)))
      (loop for half in halves
            for at from place by 2
            do (write-little flash at 2 half)))))

;;; The start

(defun check-plain-start (path)
  "The light on pin 25 goes on while the clocks start."
  (multiple-value-bind (said chip) (run-changed path #'identity)
    (cond ((string/= said "") said)
          ((zerop (length (history-pin-changes (chip-history chip)))) "no pin moves"))))

(defun check-flash-without-quad (path)
  "The boot stage sets the bit that lets the flash send on 4 lines."
  (let ((said (run-changed path #'identity :has-no-quad t)))
    (unless (string= said "")
      said)))

(defun check-checksum (path)
  (wants-text "the boot ROM starts its USB loader"
              (run-changed path (lambda (flash)
                                  (setf (aref flash 200) (logxor (aref flash 200) 1))))))

(defun check-family (path)
  "A Pico 2 does not take the file of a Pico."
  (handler-case (progn
                  (load-uf2 (make-pico2) path)
                  "the Pico 2 takes the file")
    (run-stopped (stop)
      (wants-text "of the UF2 file is wrong" (stop-reason stop)))))

;;; Instructions that ARMv6-M lacks

(defparameter *foreign-instructions*
  '((#xBF08) (#xB100) (#xF240 #x0001) (#xFBB0 #xF0F1) (#xFBA0 #x0101) (#xE850 #x0F00)
    (#xF3C0 #x0007) (#xF3EF #x8011) (#xFAB0 #xF080) (#xF8D0 #x0000) (#xE92D #x4010) (#xBA80)
    (#xF3BF #x8F2F) (#xEE07 #x0A10))
  "IT, CBZ, MOVW, UDIV, UMULL, LDREX, UBFX, MRS of BASEPRI, CLZ, the wide LDR and PUSH, a gap in
REV, CLREX and VMOV.")

(defun check-foreign-instructions (path)
  (loop for halves in *foreign-instructions*
        for wrong = (wants-text "is no instruction of ARMv6-M" (run-changed path (put-code halves)))
        when wrong
          return wrong))

;;; Accesses that are not lined up. The program makes 0x20000000 plus 1 or 2 in r0 first.

(defparameter *crooked-accesses*
  '((1 #x6801 4) (2 #x6801 4) (1 #x8801 2) (1 #x6001 4) (2 #x6001 4) (1 #x8001 2))
  "The step, a load or a store of r1 at r0, and its size.")

(defun check-crooked-accesses (path)
  (loop for (step access size) in *crooked-accesses*
        for code = (list #x2020 #x0600 (+ #x3000 step) access)
        for wrong = (wants-text (format nil "which is no multiple of ~D" size)
                                (run-changed path (put-code code)))
        when wrong
          return wrong))

(defun check-early-read-of-flash (path)
  "Without the boot stage nothing can read the flash. The first instruction jumps on to it."
  (let ((chip (make-pico)))
    (load-uf2 chip path)
    (start-program chip)
    (setf (core-state:register (chip-state:chip-core chip) 15) #x10000100)
    (wants-text "before its port is set up" (run-to chip 0.1d0))))

(defun main ()
  (with-work-folder (folder)
    (let ((path (build-program "blink" folder)))
      (report-tally (check-all (lambda (check) (funcall check path))
                               '(check-plain-start check-flash-without-quad check-checksum
                                 check-family check-foreign-instructions check-crooked-accesses
                                 check-early-read-of-flash)
                               :jobs 1
                               :name (lambda (check) (string-downcase check)))
                    "checks hold"))))

(run-driver #'main
            :about "Tests what the simulated Raspberry Pi Pico refuses. VES names the compiler.")
