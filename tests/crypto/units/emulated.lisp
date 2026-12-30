;;;; Asks the drivers of the ESP32-C6 all vectors in the emulator of its vendor.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :drivers (merge-pathnames "drivers.lisp" *load-truename*))
(require :unit-questions (merge-pathnames "unit_questions.lisp" *load-truename*))
(require :esp (merge-pathnames "esp.lisp" *load-truename*))

(defpackage :emulated
  (:use :cl :questions :drivers :unit-questions :esp)
  (:import-from :octets #:join-list #:print-hex)
  (:import-from :ves-base #:run-jobs #:fault-message #:run-driver #:run-program #:print-line
                #:with-work-folder #:outcome-output #:outcome-errors #:outcome-code
                #:has-succeeded #:decode-text))

(in-package :emulated)

(defconstant +room+ 120000
  "The bytes that the memory of the chip has for questions.")

(defconstant +most-seconds+ 120)
(defconstant +most-shown+ 6)
(defconstant +runs-at-once+ 2)

(defun split-into-runs (questions)
  "Lists of questions with room for each. One that is too long for the chip is left out."
  (let ((runs '())
        (run '())
        (size 0))
    (dolist (question questions)
      (let ((packed-size (length (pack-in-octets question))))
        (when (<= packed-size +room+)
          (when (> (+ size packed-size) +room+)
            (push (nreverse run) runs)
            (setf run '())
            (setf size 0))

          (push question run)
          (incf size packed-size))))

    (nreverse (if run
                  (cons (nreverse run) runs)
                  runs))))

(defun run-on-chip (program questions)
  (with-work-folder (folder)
    (run-program (list-emulator-words program folder)
                 :input (join-list (mapcar #'pack-in-octets questions))
                 :form :bytes
                 :seconds +most-seconds+)))

(defun list-wrong (program questions)
  "A line for each wrong answer, and one if the run ended badly."
  (let* ((outcome (run-on-chip program questions))
         (answers (read-answers (outcome-output outcome))))
    (append (loop for question in questions
                  for answer = (pop answers)
                  unless (is-right question answer)
                    collect (format nil "~A: wanted ~A, got ~A" (question-name question)
                                    (print-hex (question-wanted question))
                                    (if answer (print-hex answer) "no answer")))
            (unless (has-succeeded outcome)
              (list (format nil "exit ~A: ~A" (outcome-code outcome)
                            (decode-text (outcome-errors outcome))))))))

(defun check-driver (name is-quick)
  "Prints how many answers are right and gives whether all are."
  (let* ((program (build-driver name "reading"))
         (all (list-kind-questions (driver-test (find-driver name))))
         (runs (split-into-runs (if is-quick (take-each 20 all) all)))
         (count (reduce #'+ runs :key #'length))
         (wrong (reduce #'append
                        (run-jobs (lambda (run)
                                    (list-wrong program run))
                                  runs
                                  :jobs +runs-at-once+
                                  :on-fault (lambda (run fault)
                                              (declare (ignore run))

                                              (list (fault-message fault)))))))
    (print-line "~20A Espressif's emulator   ~D of ~D cases pass~{~%    ~A~}"
                name (- count (length wrong)) count
                (subseq wrong 0 (min +most-shown+ (length wrong))))

    (and (plusp count) (null wrong))))

(defun main (&key quick words)
  (let ((results (loop for name in (or words '("esp32_c6_sha" "esp32_c6_aes"))
                       collect (check-driver name quick))))
    (if (every #'identity results)
        0
        1)))

(run-driver #'main
            :about "Asks drivers of the ESP32-C6 all vectors in Espressif's emulator."
            :words "the names of drivers, or none for all"
            :options '(("--quick" :flag nil "takes each twentieth question")))
