;;;; Runs the drivers of the ESP32-C6 over models of their registers, which may be busy or stall.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :drivers (merge-pathnames "drivers.lisp" *load-truename*))
(require :unit-questions (merge-pathnames "unit_questions.lisp" *load-truename*))
(require :esp (merge-pathnames "esp.lisp" *load-truename*))
(require :served-units (merge-pathnames "served_units.lisp" *load-truename*))
(require :mailbox (merge-pathnames "mailbox.lisp" *load-truename*))
(require :serving (merge-pathnames "serving.lisp" *load-truename*))
(require :esp32-c6-models (merge-pathnames "esp32_c6_models.lisp" *load-truename*))

(defpackage :modelled
  (:use :cl :octets :questions :drivers :unit-questions :esp :served-units :mailbox :serving
        :esp32-c6-models)
  (:import-from :openssl-ciphers #:seal-message)
  (:import-from :ves-base #:run-driver #:run-jobs #:print-line #:with-work-folder))

(in-package :modelled)

(defconstant +most-shown+ 3)

(defstruct (trial (:constructor make-trial (title unit questions)))
  "Questions for a program over a model of its unit."
  title unit questions)

(defun ask-over-model (program trial)
  "The answers of the program."
  (let ((mailbox (make-mailbox (join-list (mapcar #'pack-in-words (trial-questions trial))))))
    (with-work-folder (folder)
      (run-with-units (list-emulator-words program folder)
                      (list (trial-unit trial) (mailbox-unit mailbox))
                      folder))

    (read-word-answers (read-given mailbox))))

(defun list-wrong-answers (program trial)
  (let ((answers (ask-over-model program trial)))
    (append (loop for question in (trial-questions trial)
                  for answer = (pop answers)
                  unless (is-right question answer)
                    collect (format nil "~A: got ~A" (question-name question)
                                    (if answer (print-hex answer) "no answer")))
            (unless (is-clear (trial-unit trial))
              (list "the unit keeps secrets at the end")))))

(defun check-trial (program trial)
  "What is wrong, as a list of texts. An access that the model refuses ends the program."
  (handler-case (list-wrong-answers program trial)
    (refused-access (fault)
      (list (princ-to-string fault)))))

(defun count-octets (question)
  (reduce #'+ (question-fields question) :key #'length))

(defun list-hashing-trials (is-long)
  "Published cases, a unit that is busy at first, and one that stops at its second block."
  (let ((short (remove-if-not (lambda (question) (< (count-octets question) 200))
                              (list-kind-questions "hashing"))))
    (append (list (make-trial "vectors" (make-sha) (take-each (if is-long 5 60) short))
                  (make-trial "busy at first" (make-sha :busy-at-first t) (subseq short 0 4)))
            (when is-long
              (list (make-trial "stalls"
                                (make-sha :stalls-at 2)
                                (list (make-question "200 bytes" 1 (list (make-octets 200))
                                                     (encode-text "stalled")))))))))

(defun list-stalled-seals ()
  "A seal takes 9 blocks here. The first pass of an opening takes the same 9, then come 3."
  (let* ((key (make-octets 16))
         (nonce (make-octets 13))
         (extra (encode-text "extra"))
         (message (make-range 40 1))
         (sealed (seal-message "AES-128-CCM" key nonce extra message 8))
         (hidden (subseq sealed 0 40))
         (opened (list key nonce extra hidden (subseq sealed 40)))
         (refused (octets 0)))
    (list (make-trial "stalls in a seal"
                      (make-aes :stalls-at 5)
                      (list (make-question "a seal" 8
                                           (list key nonce extra message (octets 8))
                                           (make-octets 40))))
          (make-trial "stalls before the tag"
                      (make-aes :stalls-at 5)
                      (list (make-question "an opening" 9 opened (join-octets hidden refused))))
          (make-trial "stalls after the tag"
                      (make-aes :stalls-at 11)
                      (list (make-question "an opening" 9 opened
                                           (join-octets (make-octets 40) refused)))))))

(defun list-sealing-trials (is-long)
  "Published cases, a unit in a strange state at first, and one that stops in each pass."
  (let* ((questions (list-kind-questions "sealing"))
         (some (subseq questions 1 4)))
    (append (list (make-trial "vectors" (make-aes) (take-each (if is-long 40 400) questions))
                  (make-trial "busy at first" (make-aes :busy-at-first t) some)
                  (make-trial "after DMA" (make-aes :after-dma t) some))
            (when is-long
              (list-stalled-seals)))))

(defun check-driver (name is-long)
  "Prints how many trials went well and gives whether all did."
  (let* ((program (build-driver name "mailbox"))
         (trials (if (string= (driver-test (find-driver name)) "hashing")
                     (list-hashing-trials is-long)
                     (list-sealing-trials is-long)))
         (wrong (loop for trial in trials
                      for faults in (run-jobs (lambda (trial) (check-trial program trial)) trials)
                      when faults
                        collect (format nil "~A: ~{~A~^; ~}" (trial-title trial)
                                        (subseq faults 0 (min +most-shown+ (length faults)))))))
    (print-line "~20A our own model          ~D of ~D cases pass~{~%    ~A~}"
                name (- (length trials) (length wrong)) (length trials) wrong)

    (null wrong)))

(defun main (&key long words)
  (let ((results (loop for name in (or words '("esp32_c6_sha" "esp32_c6_aes"))
                       collect (check-driver name long))))
    (if (every #'identity results)
        0
        1)))

(run-driver #'main
            :about "Runs drivers of the ESP32-C6 over models of their registers."
            :words "the names of drivers, or none for all"
            :options '(("--long" :flag nil "asks more, also of units that stall")))
