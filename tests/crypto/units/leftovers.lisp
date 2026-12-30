;;;; Searches memory, registers and unit for a secret after each driver, in Espressif's emulator.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :debugger (merge-pathnames "../runs/debugger.lisp" *load-truename*))
(require :symbols (merge-pathnames "../runs/symbols.lisp" *load-truename*))
(require :drivers (merge-pathnames "drivers.lisp" *load-truename*))
(require :unit-questions (merge-pathnames "unit_questions.lisp" *load-truename*))
(require :esp (merge-pathnames "esp.lisp" *load-truename*))
(require :serving (merge-pathnames "serving.lisp" *load-truename*))
(require :pieces (merge-pathnames "pieces.lisp" *load-truename*))

(defpackage :leftovers
  (:use :cl :octets :questions :debugger :symbols :drivers :unit-questions :esp :serving :pieces)
  (:import-from :openssl-ciphers #:seal-message #:name-aes)
  (:import-from :ves-base #:run-driver #:print-line #:with-work-folder #:with-program
                #:send-input #:close-input #:join-path))

(in-package :leftovers)

(defconstant +stack-size+ #x8000)
(defconstant +register-count+ 33)

(defconstant +packet-size+ 512
  "The bytes that the emulator gives in one packet.")

(defstruct (trace-case (:conc-name case-)
                       (:constructor make-case (title question secrets)))
  "secrets holds pairs of a name and the bytes that must not stay."
  title question secrets)

(defstruct (range (:constructor make-range-of (name first end)))
  name first end)

(defparameter *stack* (make-range-of "stack" (- +stack-end+ +stack-size+) +stack-end+))

(defparameter *units*
  (list (cons "esp32_c6_sha" (make-range-of "unit" #x60089040 #x600890C0))
        (cons "esp32_c6_aes" (make-range-of "unit" #x60088000 #x60088060))))

(defun make-noise (size start)
  (map 'octets (lambda (index)
                 (ldb (byte 8 0) (+ start (* 73 index index) (* 29 index))))
       (make-range size)))

(defparameter *text* (make-noise 100 11))

(defun list-hashing-cases ()
  (list (make-case "hash" (make-probe 1 *text*) (list (cons "message" *text*)))))

(defun list-sealing-cases (key-size)
  (let* ((key (make-noise key-size 7))
         (nonce (make-range 13))
         (extra (encode-text "extra"))
         (sealed (seal-message (name-aes key "CCM") key nonce extra *text* 8))
         (hidden (subseq sealed 0 100))
         (tag (subseq sealed 100))
         (secrets (list (cons "key" key)
                        (cons "text" *text*)
                        (cons "stream" (xor-octets *text* hidden)))))
    (list (make-case (format nil "seal, key ~D" key-size)
                     (make-probe 8 key nonce extra *text* (octets 8)) secrets)
          (make-case (format nil "open, key ~D" key-size)
                     (make-probe 9 key nonce extra hidden tag) secrets)
          (make-case (format nil "refuse, key ~D" key-size)
                     (make-probe 9 key nonce extra hidden (make-octets 8))
                     (append secrets (list (cons "right tag" tag)))))))

(defun list-cases (name)
  (if (string= (driver-test (find-driver name)) "hashing")
      (list-hashing-cases)
      (append (list-sealing-cases 16) (list-sealing-cases 32))))

(defun find-ending (folder)
  "Where the start code takes over when the program ends."
  (first (find-addresses (read-symbols (find-start-code folder)) "exit")))

(defun run-to (port address)
  (ask port (format nil "Z0,~(~X~),4" address))
  (ask port "c"))

(defun read-range (port range)
  (join-list (loop for first from (range-first range) below (range-end range) by +packet-size+
                   collect (read-memory port first
                                        (min +packet-size+ (- (range-end range) first))))))

(defun read-register-octets (port)
  (join-list (loop for word in (read-registers port)
                   repeat +register-count+
                   collect (write-little word 4))))

(defun read-places (port ranges)
  "Pairs of a name and all bytes of that place."
  (cons (cons "registers" (read-register-octets port))
        (loop for range in ranges
              collect (cons (range-name range) (read-range port range)))))

(defun keep-after (program question unit)
  "What the registers, the stack and the unit hold when the program ends."
  (with-work-folder (folder)
    (let ((words (list-emulator-words program folder))
          (path (join-path folder "port")))
      (with-program (emulator (start-at-port words path))
        (send-input emulator (pack-in-octets question))
        (close-input emulator)

        (let ((port (open-port path)))
          (unwind-protect
               (progn
                 (run-to port (find-ending folder))
                 (read-places port (list *stack* unit)))
            (close-port port)))))))

(defun list-left (places secrets)
  (loop for (secret-name . secret) in secrets
        for pieces = (list-pieces secret)
        append (loop for (place-name . memory) in places
                     for count = (count-pieces memory pieces)
                     when (plusp count)
                       collect (format nil "~A in the ~A, ~D words"
                                       secret-name place-name count))))

(defun check-case (name program case)
  "Prints what stays and gives whether nothing does."
  (let* ((unit (cdr (assoc name *units* :test #'string=)))
         (places (keep-after program (case-question case) unit))
         (left (list-left places (case-secrets case))))
    (when (every #'zerop (cdr (assoc "stack" places :test #'string=)))
      (error "the stack was not read"))

    (print-line "~14A ~14A ~:[leaves nothing~;~:*~{~A~^; ~}~]" name (case-title case) left)

    (null left)))

(defun main (&key words)
  (let ((results (loop for name in (or words (mapcar #'car *units*))
                       for program = (build-driver name "reading")
                       append (loop for case in (list-cases name)
                                    collect (check-case name program case)))))
    (if (every #'identity results)
        0
        1)))

(run-driver #'main
            :about "Searches for secrets that the drivers of the ESP32-C6 leave."
            :words "the names of drivers, or none for all")
