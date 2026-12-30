;;;; Runs the driver for the noise source of the RP2350 on the simulated Pico 2, over a model.

(require :pico2-chip (merge-pathnames "pico2_chip.lisp" *load-truename*))
(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :questions (merge-pathnames "../questions.lisp" *load-truename*))
(require :hmac-drbg (merge-pathnames "../models/hmac_drbg.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))
(require :drivers (merge-pathnames "drivers.lisp" *load-truename*))
(require :driver-checks (merge-pathnames "driver_checks.lisp" *load-truename*))
(require :pico2-run (merge-pathnames "pico2_run.lisp" *load-truename*))
(require :rp2350-noise-model (merge-pathnames "rp2350_noise_model.lisp" *load-truename*))

(defpackage :rp2350-noise
  (:use :cl :octets :questions :hmac-drbg :drivers :driver-checks :pico2-run
        :rp2350-noise-model)
  (:import-from :openssl-digests #:compute-digest)
  (:import-from :ves-base #:run-driver #:run-jobs))

(in-package :rp2350-noise)

(defconstant +enough+ 3200
  "The tenths of a bit that a seed needs.")

(defconstant +runs-at-once+ 2)
(defconstant +all-seeds+ 6)
(defconstant +fewest-pieces+ 18)

(defconstant +read-bits+ 1)
(defconstant +change-setting+ 2)
(defconstant +open-source+ 3)
(defconstant +drop+ 4)

(defparameter *name* "rp2350_noise")

(defun write-start (name distance)
  (format nil "var ~A = UNIT::start(device, UNIT::Setting { chain = 0, distance = ~D })"
          name distance))

(defparameter *start* (write-start "one" 25))
(defparameter *stop* "device = UNIT::stop(one)")

(defparameter *misuses*
  `(("nothing wrong" nil (,*start* "_ = UNIT::sample(one)" ,*stop*))
    ("a second listener on the unit" "V0521" (,*start* ,(write-start "two" 25) ,*stop*))
    ("a bit after the end" "V0521" (,*start* ,*stop* "_ = UNIT::sample(one)"))
    ("a bit is dropped without a word" "V0215" (,*start* "UNIT::sample(one)" ,*stop*))
    ("a distance the unit does not allow" "V0412" (,(write-start "one" 16) ,*stop*))
    ("a register is written" "V0218" ("device.checks_off = 0"))
    ("the setting is changed behind the driver" "V0218" (,*start* "one.next = 0" ,*stop*))
    ("a branch depends on a bit" "V1102"
     (,*start*
      "when UNIT::sample(one) {"
      "    Some(bit) -> when bit {"
      "        0 -> none"
      "        _ -> none"
      "    }"
      "    Nothing -> none"
      "}"
      ,*stop*)))
  "A title, the error that must come, and the lines.")

(defstruct (trial (:constructor make-trial (title chain distance count end faults)))
  "count bytes of noise and the word that the answer ends with. faults goes to the model."
  title chain distance count end faults)

(defun pack-setting (chain distance &optional (quality 1))
  (join-octets (octets chain) (write-little distance 2) (octets quality)))

(defun pack-bits (words)
  "The bytes of noise as the program gives them: 32 bits of each word, the lowest first."
  (join-list (loop for word in words
                   collect (write-little word 4))))

(defun run-noise (program question &key keeps-path faults)
  (run-questions program (list question) :sha256
                 (lambda (board)
                   (apply #'attach-noise board faults))
                 :keeps-path keeps-path))

(defun list-wrong (run wanted chain distance)
  "What is wrong with a run that has one answer."
  (let ((answers (run-answers run))
        (noise (run-unit run))
        (setting (make-setting chain distance)))
    (append (list-bad-ends run)
            (unless (equalp answers (list wanted))
              (list (format nil "got~{ ~A~}, wanted ~A" (mapcar #'print-hex answers)
                            (print-hex wanted))))
            (unless (every (lambda (group) (equal (group-setting group) setting))
                           (list-groups noise))
              (list "a group was collected under another setting"))
            (unless (is-noise-clear noise)
              (list "the unit runs on or keeps noise at the end")))))

(defun list-new-words (groups)
  "The driver drops the first group, and one that is the same as the last."
  (loop for (before group) on groups
        while group
        unless (equal (group-words before) (group-words group))
          append (group-words group)))

(defun check-trial (program trial)
  (let* ((chain (trial-chain trial))
         (distance (trial-distance trial))
         (count (trial-count trial))
         (question (make-probe +read-bits+ (pack-setting chain distance) (make-octets count)))
         (run (run-noise program question :faults (trial-faults trial)))
         (noise (pack-bits (list-new-words (list-groups (run-unit run)))))
         (wanted (join-octets (subseq noise 0 (min count (length noise)))
                              (encode-text (trial-end trial)))))
    (make-check (trial-title trial) (list-wrong run wanted chain distance))))

(defun list-reset-trials ()
  (loop for (resets name) in '((:keeps "keeps") (:clears "clears") (:clears-late "clears late"))
        append (loop for (title chain distance count) in '(("17" 0 17 200)
                                                           ("25" 3 25 200)
                                                           ("1,000" 1 1000 25))
                     collect (make-trial (format nil "distance ~A, reset ~A" title name)
                                         chain distance count ""
                                         (list :resets resets
                                               :is-left-on (eq resets :clears))))))

(defun list-fault-trials ()
  (list (make-trial "distance 10,000" 2 10000 24 "" '())
        (make-trial "stops for good" 0 25 60 "stalled" '(:stops-after 3))
        (make-trial "never starts" 0 25 60 "stalled" '(:stops-after 0))
        (make-trial "interrupted after each group" 0 17 100 "" '(:is-interrupted t))
        (make-trial "repeats a group" 0 25 60 "stalled" '(:repeats-after 2))
        (make-trial "gives nothing but ones" 0 25 60 "stalled" '(:bias 1))
        (make-trial "forgets its registers" 0 25 60 "" '(:forgets-after 2))
        (make-trial "forgets at once" 0 25 60 "" '(:forgets-after 0))))

(defun list-trial-checks (program)
  (run-jobs (lambda (trial)
              (check-trial program trial))
            (append (list-reset-trials) (list-fault-trials))
            :jobs +runs-at-once+))

(defun check-second-setting (program)
  "A stop and a new start with another setting. The first group after each start is dropped."
  (let* ((count 30)
         (question (make-probe +change-setting+ (pack-setting 0 25) (make-octets count)
                               (octets) (pack-setting 3 100)))
         (run (run-noise program question))
         (groups (list-groups (run-unit run)))
         (wanted (loop for (chain distance) in '((0 25) (3 100))
                       for setting = (make-setting chain distance)
                       for own = (remove setting groups :key #'group-setting :test-not #'equal)
                       collect (subseq (pack-bits (mapcan (lambda (group)
                                                            (copy-list (group-words group)))
                                                          (rest own)))
                                       0 count))))
    (make-check "a second setting after a stop"
                (append (list-bad-ends run)
                        (unless (and (equalp (run-answers run) (list (join-list wanted)))
                                     (is-noise-clear (run-unit run)))
                          (list "other bits"))))))

(defun list-samples (groups)
  "Each bit of noise as the program hashes it, in a word of its own."
  (loop for group in groups
        append (loop for word in (group-words group)
                     append (loop for place below 32
                                  collect (octets (ldb (byte 1 place) word) 0 0 0)))))

(defun find-random-octets (groups quality)
  "What the source gives after its first two seeds."
  (let* ((count (ceiling +enough+ quality))
         (samples (list-samples groups))
         (seeds (loop for start in (list 0 count)
                      collect (compute-digest "SHA256"
                                              (join-list (subseq samples start
                                                                 (+ start count)))))))
    (generate-octets (make-generator (join-octets (join-list seeds) (encode-text "board"))) 32)))

(defun run-source (program quality seed &key keeps-path faults)
  (run-noise program
             (make-probe +open-source+ (pack-setting 0 25 quality))
             :keeps-path keeps-path
             :faults (list* :seed seed faults)))

(defun check-quality (program quality)
  "quality is in tenths of a bit for each sample."
  (let* ((run (run-source program quality quality))
         (wanted (find-random-octets (rest (list-groups (run-unit run))) quality)))
    (make-check (format nil "random bytes, ~D tenths of a bit" quality)
                (list-wrong run wanted 0 25))))

(defun check-broken-source (program title wanted faults)
  (make-check (format nil "random bytes, the unit ~A" title)
              (list-wrong (run-source program 10 7 :faults faults) (encode-text wanted) 0 25)))

(defun list-source-checks (program)
  (append (loop for quality in '(1 5 10)
                collect (check-quality program quality))
          (list (check-broken-source program "prefers ones" "broken" '(:bias 8/10))
                (check-broken-source program "repeats a group" "stalled" '(:repeats-after 3))
                (check-broken-source program "stops" "stalled" '(:stops-after 4)))))

(defun check-leftovers (program)
  (let* ((run (run-noise program
                         (make-probe +drop+ (pack-setting 0 25) (make-octets 500))))
         (pieces (remove-duplicates (loop for group in (list-groups (run-unit run))
                                          append (group-words group)))))
    (make-check "leftovers, 500 bits"
                (if (and (>= (length pieces) +fewest-pieces+)
                         (equalp (run-answers run) (list (encode-text "dropped"))))
                    (append (list-bad-ends run) (find-left run pieces))
                    (list "the run is too short")))))

(defun check-paths (program)
  (let ((tracks (loop for seed from 1 to +all-seeds+
                      collect (read-track (run-source program 5 seed :keeps-path t)))))
    (check-one-track (format nil "a source opens in ~:D cycles, one path"
                             (third (first tracks)))
                     tracks)))

(defun main ()
  (let ((program (build-driver *name* "mailbox")))
    (flet ((report (checks)
             (every #'identity (loop for check in checks
                                     collect (report-check *name* check)))))
      (if (every #'identity
                 (list (report (list-trial-checks program))
                       (report (list (check-second-setting program)))
                       (report (list-source-checks program))
                       (report (list (check-leftovers program)))
                       (report (list (check-paths program)))
                       (report (list (check-proofs *name*)))
                       (report (list-misuse-checks *name* *misuses*))))
          0
          1))))

(run-driver #'main :about "Tests the driver for the noise source of the RP2350.")
