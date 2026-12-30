;;;; Runs the driver for the hash unit of the RP2350 on the simulated Pico 2, over a model.

(require :pico2-chip (merge-pathnames "pico2_chip.lisp" *load-truename*))
(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :drivers (merge-pathnames "drivers.lisp" *load-truename*))
(require :driver-checks (merge-pathnames "driver_checks.lisp" *load-truename*))
(require :pieces (merge-pathnames "pieces.lisp" *load-truename*))
(require :unit-questions (merge-pathnames "unit_questions.lisp" *load-truename*))
(require :pico2-run (merge-pathnames "pico2_run.lisp" *load-truename*))
(require :rp2350-sha-model (merge-pathnames "rp2350_sha_model.lisp" *load-truename*))

(defpackage :rp2350-sha
  (:use :cl :octets :questions :groups :drivers :driver-checks :pieces :unit-questions
        :pico2-run :rp2350-sha-model)
  (:import-from :ves-base #:run-driver #:run-jobs))

(in-package :rp2350-sha)

(defconstant +parts+ 8)
(defconstant +runs-at-once+ 2)
(defconstant +all-fillings+ 6)

(defconstant +hash+ 1)
(defconstant +hash-in-parts+ 2)
(defconstant +hash-two+ 3)
(defconstant +drop+ 5)

(defparameter *name* "rp2350_sha")
(defparameter *start* "var one = UNIT::start(device)")
(defparameter *stop* "device = UNIT::stop(one)")

(defparameter *misuses*
  `(("nothing wrong" nil (,*start* "_ = UNIT::add(one, \"text\")" ,*stop*))
    ("a second hash on the unit" "V0521"
     (,*start* "var two = UNIT::start(device)" ,*stop*))
    ("a whole hash beside another" "V0521"
     (,*start* "_ = UNIT::hash(device, \"text\")" ,*stop*))
    ("a hash is copied" "V0521" (,*start* "other = one" ,*stop* "_ = UNIT::stop(other)"))
    ("bytes after the end" "V0521" (,*start* ,*stop* "_ = UNIT::add(one, \"text\")"))
    ("a stall is ignored" "V0215" (,*start* "UNIT::add(one, \"text\")" ,*stop*))
    ("a register is written" "V0218" ("device.control = 1"))
    ("a register of a hash is written" "V0218" (,*start* "one.device.control = 1" ,*stop*))
    ("the digest is read too early" "V0901" ("_ = device.digest[0]"))
    ("a branch depends on a digest" "V1102"
     ("when UNIT::hash(device, \"text\") {"
      "    Some(digest) -> when digest[0] {"
      "        0 -> none"
      "        _ -> none"
      "    }"
      "    Nothing -> none"
      "}")))
  "A title, the error that must come, and the lines.")

(defun run-hashes (program questions &key keeps-path faults)
  "faults goes to the model."
  (run-questions program questions :trng
                 (lambda (board)
                   (apply #'attach-sha board faults))
                 :keeps-path keeps-path))

(defun list-wrong-answers (questions run)
  (loop with answers = (run-answers run)
        for question in questions
        for answer = (pop answers)
        unless (is-right question answer)
          collect (format nil "~A: got ~A" (question-name question)
                          (if answer (print-hex answer) "no answer"))))

(defun list-wrong (questions run &key may-keep)
  "A unit that has stalled may keep what it holds."
  (append (list-wrong-answers questions run)
          (list-bad-ends run)
          (unless (or may-keep (is-sha-clear (run-unit run)))
            (list "the unit keeps something of the message at the end"))))

(defun check-vectors (program)
  (let* ((questions (list-kind-questions "hashing"))
         (parts (loop for start below +parts+
                      collect (take-each +parts+ (nthcdr start questions))))
         (wrong (reduce #'append
                        (run-jobs (lambda (part)
                                    (list-wrong part (run-hashes program part)))
                                  parts
                                  :jobs +runs-at-once+))))
    (make-check (format nil "~D of ~D cases pass"
                        (max 0 (- (length questions) (length wrong))) (length questions))
                wrong)))

(defun ask-for-stall (work)
  (make-question "200 bytes" work (list (make-octets 200)) (encode-text "stalled")))

(defun list-faulty-runs ()
  "A title, the questions, and what is wrong with the unit."
  (let* ((pairs (remove +hash-two+ (list-kind-questions "hashing")
                        :key #'question-work :test #'/=))
         (whole (subseq pairs 100 103))
         (stalled (list (ask-for-stall +hash+)))
         (lost (cons (ask-for-stall +hash-in-parts+) whole))
         (dropped (list (make-question "dropped" +drop+ (list (make-octets 200))
                                       (encode-text "dropped")))))
    `(("begun by a former program" ,whole (:is-begun t))
      ("stops after a block" ,stalled (:stalls-at 2))
      ("stops after the last block" ,stalled (:stalls-at 4))
      ("pauses for longer than the driver waits" ,stalled (:pauses-at 2))
      ("a hash is dropped in the middle" ,dropped ())
      ("loses a word, then works again" ,lost (:loses-at 2))
      ("loses a word of the last block" ,lost (:loses-at 4)))))

(defun list-fault-checks (program)
  (loop for (title questions faults) in (list-faulty-runs)
        for run = (run-hashes program questions :faults faults)
        collect (make-check title
                            (list-wrong questions run :may-keep (getf faults :stalls-at)))))

(defun list-leftover-checks (program)
  (loop with text = (make-filling 100 5)
        for (title work) in `(("whole" ,+hash+) ("in parts" ,+hash-in-parts+))
        for run = (run-hashes program (list (make-probe work text)))
        collect (make-check (format nil "leftovers, ~A" title)
                            (append (list-bad-ends run)
                                    (find-left run (list-pieces text))))))

(defun list-path-checks (program)
  (loop for (title work size) in `(("a hash of 200 bytes" ,+hash+ 200)
                                   ("a hash in parts" ,+hash-in-parts+ 130))
        for tracks = (loop for filling below +all-fillings+
                           for question = (make-probe work (make-filling size filling))
                           collect (read-track (run-hashes program (list question)
                                                           :keeps-path t)))
        collect (check-one-track (format nil "~A, ~D instructions, one path"
                                         title (first (first tracks)))
                                 tracks)))

(defun main ()
  (let ((program (build-driver *name* "mailbox")))
    (flet ((report (checks)
             (every #'identity (loop for check in checks
                                     collect (report-check *name* check)))))
      (if (every #'identity
                 (list (report (list (check-vectors program)))
                       (report (list-fault-checks program))
                       (report (list-leftover-checks program))
                       (report (list-path-checks program))
                       (report (list (check-proofs *name*)))
                       (report (list-misuse-checks *name* *misuses*))))
          0
          1))))

(run-driver #'main :about "Tests the driver for the hash unit of the RP2350.")
