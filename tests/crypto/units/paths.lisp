;;;; Runs each driver in Espressif's emulator with different secrets and compares its path.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :symbols (merge-pathnames "../runs/symbols.lisp" *load-truename*))
(require :traces (merge-pathnames "../runs/traces.lisp" *load-truename*))
(require :drivers (merge-pathnames "drivers.lisp" *load-truename*))
(require :unit-questions (merge-pathnames "unit_questions.lisp" *load-truename*))
(require :esp (merge-pathnames "esp.lisp" *load-truename*))

(defpackage :paths
  (:use :cl :octets :questions :groups :symbols :traces :drivers :unit-questions :esp)
  (:import-from :ves-base #:run-driver #:run-jobs #:print-line #:with-work-folder))

(in-package :paths)

(defconstant +all-fillings+ 6)

(defparameter *nonce* (make-range 13))
(defparameter *extra* (encode-text "extra"))

(defun ask-to-seal (key-size tag-size)
  (lambda (filling)
    (make-probe 8 (make-filling key-size filling) *nonce* *extra* (make-filling 100 filling)
                (octets tag-size))))

(defun ask-to-refuse (filling)
  (make-probe 9 (make-filling 16 filling) *nonce* *extra* (make-filling 100 filling)
              (encode-text "tttttttt")))

(defparameter *cases*
  (list (list "esp32_c6_sha" "hash of 200 bytes"
              (lambda (filling)
                (make-probe 1 (make-filling 200 filling))))
        (list "esp32_c6_sha" "hash in parts"
              (lambda (filling)
                (make-probe 2 (make-filling 130 filling))))
        (list "esp32_c6_aes" "seal" (ask-to-seal 16 8))
        (list "esp32_c6_aes" "refuse" #'ask-to-refuse)
        (list "esp32_c6_aes" "seal, key of 32 bytes" (ask-to-seal 32 16)))
  "A driver, a title, and a function from the number of a filling to a question.")

(defun find-watched-range (program)
  "All functions but the first, which clears the memory and starts the others."
  (let* ((addresses (symbol-addresses (read-symbols program)))
         (shift (- +program-home+ +linked+)))
    (format nil "0x~(~X~)..0x~(~X~)"
            (+ (aref addresses 1) shift)
            (+ (aref addresses (1- (length addresses))) shift #x1000))))

(defun list-traced-words (program folder)
  (append (list-emulator-words program folder)
          (list "-icount" "shift=0" "-accel" "tcg,one-insn-per-tb=on" "-d" "exec,nochain"
                "-dfilter" (find-watched-range program))))

(defun find-path-of (program question)
  "How many instructions ran, and a number for their addresses."
  (let ((mixture (make-mixture))
        (count 0))
    (with-work-folder (folder)
      (let ((printed (run-logged (list-traced-words program folder)
                                 (pack-in-octets question)
                                 (make-place-reader
                                  (lambda (place)
                                    (when (< (1- +program-home+) place +start-home+)
                                      (incf count)
                                      (mix-in mixture place)))))))
        (when (zerop (length printed))
          (error "~A gives no answer" program))))

    (list count (mixture-number mixture))))

(defun check-case (name program title make-question)
  "Prints how many paths the fillings take and gives whether it is one."
  (let* ((paths (run-jobs (lambda (filling)
                            (find-path-of program (funcall make-question filling)))
                          (loop for filling below +all-fillings+
                                collect filling)
                          :jobs +runs-at-once+))
         (count (length (remove-duplicates paths :test #'equal)))
         (steps (reduce #'min paths :key #'first)))
    (print-line "~14A ~24A ~9D instructions, ~:[~D PATHS~;one path~]"
                name title steps (= count 1) count)

    (and (= count 1) (plusp steps))))

(defun main (&key words)
  (let ((results (loop for name in (or words '("esp32_c6_sha" "esp32_c6_aes"))
                       for program = (build-driver name "reading")
                       append (loop for (driver title make-question) in *cases*
                                    when (string= driver name)
                                      collect (check-case name program title make-question)))))
    (if (every #'identity results)
        0
        1)))

(run-driver #'main
            :about "Compares the paths that drivers of the ESP32-C6 take with different secrets."
            :words "the names of drivers, or none for all")
