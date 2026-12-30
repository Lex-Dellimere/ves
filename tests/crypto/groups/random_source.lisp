;;;; The random source against a model of SP 800-90A HMAC_DRBG and the noise tests.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :hmac-drbg (merge-pathnames "../models/hmac_drbg.lisp" *load-truename*))
(require :noise-limits (merge-pathnames "../models/noise_limits.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))

(defpackage :random-source-group
  (:use :cl :octets :questions :groups :hmac-drbg :noise-limits :seeded-random :openssl-digests))

(in-package :random-source-group)

(defconstant +enough+ 3200
  "The tenths of a bit that a seed needs.")

(defconstant +most-octets+ 16384
  "The bytes that a source gives between two seeds.")

(defconstant +seed-count+ 2)
(defconstant +copies+ 4)
(defconstant +start-up+ 1024)

(defparameter *nothing* (make-octets 0))

(defstruct collector
  "Seeds from samples. entropy is that of one sample in tenths of a bit."
  limits entropy (samples *nothing*) (waiting '()) (gathered 0) (seeds '()))

(defun open-collector (quality)
  "A quality above 10 is that of a source of words, 10 higher."
  (if (<= quality 10)
      (make-collector :limits (find-limits-of-bits quality) :entropy quality)
      (make-collector :limits (find-limits-of-words (- quality 10))
                      :entropy (* 10 (- quality 10)))))

(defun is-healthy (collector)
  (let ((samples (collector-samples collector)))
    (and (plusp (length samples))
         (first (last (list-healthy samples (collector-limits collector)))))))

(defun keep-seed (collector)
  "Makes a seed when enough entropy has come and fewer than two seeds wait."
  (when (and (>= (collector-gathered collector) +enough+)
             (< (length (collector-seeds collector)) +seed-count+))
    (let ((seed (compute-digest "SHA256" (join-list (reverse (collector-waiting collector))))))
      (setf (collector-seeds collector) (append (collector-seeds collector) (list seed)))
      (setf (collector-waiting collector) '())
      (setf (collector-gathered collector) 0))))

(defun take-sample (collector sample)
  (push (make-octets +copies+ sample) (collector-waiting collector))
  (incf (collector-gathered collector) (collector-entropy collector))
  (keep-seed collector))

(defun find-end (states)
  "How many samples count: up to the first after the start that fails a test, or all."
  (let ((broken (position nil states :start (min +start-up+ (length states)))))
    (if broken
        (1+ broken)
        (length states))))

(defun gather-samples (collector samples)
  "Takes samples up to the first that breaks the source, and tells whether none did."
  (let* ((before (length (collector-samples collector)))
         (whole (join-octets (collector-samples collector) samples))
         (states (list-healthy whole (collector-limits collector)))
         (end (find-end states))
         (checked (subseq states (min (1- +start-up+) end) end)))
    (loop for place from before below end
          do (take-sample collector (aref whole place)))

    (setf (collector-samples collector) (subseq whole 0 end))

    (and (= end (length whole)) (every #'identity checked))))

(defun spend-seeds (collector)
  "The bytes of a reseed: 64, with zeros where no second seed is ready."
  (let ((seeds (join-list (collector-seeds collector))))
    (setf (collector-seeds collector) '())

    (join-octets seeds (make-octets (- 64 (length seeds))))))

(defstruct opened
  "An opened source, and how many bytes it gave since its last seed."
  collector generator (given 0))

(defun mark-answer (is-yes)
  (octets (if is-yes 1 0)))

(defun fill-buffer (opened size)
  (cond ((> (+ (opened-given opened) size) +most-octets+) (encode-text "-"))
        (t (incf (opened-given opened) size)
           (generate-octets (opened-generator opened) size))))

(defun refresh-source (opened)
  (let* ((collector (opened-collector opened))
         (is-ready (and (collector-seeds collector) (is-healthy collector))))
    (when is-ready
      (mix-seed (opened-generator opened) (spend-seeds collector))
      (setf (opened-given opened) 0))

    (mark-answer is-ready)))

(defun run-event (opened event)
  "The answer to a fill (f), a short fill (s) or a refresh (r), behind the letter of the event."
  (join-octets (encode-text (string event))
               (ecase event
                 (#\f (fill-buffer opened 256))
                 (#\s (fill-buffer opened 5))
                 (#\r (refresh-source opened)))))

(defun use-source (collector later events label)
  "The answers of a source that opens on two seeds. later holds the samples that come after that."
  (let ((opened (make-opened
                 :collector collector
                 :generator (make-generator (join-octets (spend-seeds collector) label)))))
    (join-octets (mark-answer (gather-samples collector later))
                 (join-list (loop for event across events
                                  collect (run-event opened event))))))

(defun ask-source (name samples later quality events &optional (label *nothing*))
  (let* ((collector (open-collector quality))
         (first-answer (mark-answer (gather-samples collector samples)))
         (opens (and (is-healthy collector)
                     (= (length (collector-seeds collector)) +seed-count+))))
    (make-question name 1
                   (list samples (make-octets quality) (encode-text events) *nothing* label later)
                   (join-octets first-answer
                                (if opens
                                    (use-source collector later events label)
                                    (encode-text "-"))))))

(defun draw-fair-bits (source count)
  (let ((samples (make-octets count)))
    (dotimes (place count samples)
      (setf (aref samples place) (draw-bits source 1)))))

(defun list-bit-sources (source)
  (loop for index below 60
        for quality = (draw-range source 3 11)
        for samples = (draw-fair-bits source (choose source '(500 1023 1024 2500 4000)))
        for later = (draw-fair-bits source (choose source '(0 1 200 700 2500)))
        for events = (coerce (choose-many source "ffsr" 8) 'string)
        for label = (draw-bytes source (draw-below source 20))
        collect (ask-source (format nil "random ~D" index) samples later quality events label)))

(defun list-word-sources (source)
  (loop for index below 24
        for samples = (draw-bytes source 1100)
        for later = (draw-bytes source (draw-below source 400))
        collect (ask-source (format nil "random, words ~D" index) samples later
                            (+ 11 (mod index 8)) "sfrsr")))

(defun repeat-event (event count)
  (make-string count :initial-element event))

(defun list-full-sources (samples)
  "Sources that give all they may give, and one that breaks on its way."
  (list (ask-source "random, past 16 KiB" samples samples 8
                    (concatenate 'string (repeat-event #\f 63) "sssffrf"))
        (ask-source "random, all of 16 KiB" samples samples 8
                    (concatenate 'string (repeat-event #\f 64) "srf"))
        (ask-source "random, stuck source"
                    (join-octets (subseq samples 0 3000) (make-octets 1000))
                    *nothing* 8 "f")))

(defun list-exact-sources (source)
  "Sources that get just enough samples for a seed, or one fewer."
  (loop with exact = (draw-fair-bits source 1024)
        with samples = (join-octets (subseq exact 0 640) (subseq exact 0 384))
        for count in '(319 320 639 640 641)
        collect (ask-source (format nil "random, ~D later samples" count) samples
                            (draw-fair-bits source count) 10 "frfrf")))

(defun list-questions ()
  (let* ((source (make-chance 5))
         (bit-sources (list-bit-sources source))
         (word-sources (list-word-sources source))
         (samples (draw-fair-bits source 4000))
         (exact-sources (list-exact-sources source))
         (stuck (join-octets (draw-fair-bits source 700) (make-octets 60))))
    (append bit-sources
            word-sources
            (list-full-sources samples)
            exact-sources
            (list (ask-source "random, refresh from a broken source" samples stuck 10 "frf")))))

(defun probe-source (samples &optional (events ""))
  (make-probe 1 samples (make-octets 10) (encode-text events)))

(defun list-secrets ()
  (list (make-secret "Random::gather"
                     (lambda (filling)
                       (probe-source (draw-fair-bits (make-chance filling) 40))))
        (make-secret "Random::open and fill"
                     (lambda (filling)
                       (probe-source (draw-fair-bits (make-chance filling) 1030) "s"))
                     :fillings 2)))

(defparameter *stops* '("keep_seed" "open" "fill" "refresh" "close" "stop"))

(defun list-states (collector)
  "The secrets of a generator before and after a fill of 5 bytes."
  (let* ((generator (make-generator (spend-seeds collector)))
         (start `(("key at the start" . ,(generator-key generator))
                  ("value at the start" . ,(generator-value generator)))))
    (generate-octets generator 5)

    `(,@start
      ("key after a fill" . ,(generator-key generator))
      ("value after a fill" . ,(generator-value generator)))))

(defun list-leftovers (mark)
  (let* ((samples (draw-fair-bits (make-chance (read-big (funcall mark 16 9))) 1100))
         (collector (open-collector 10)))
    (gather-samples collector samples)

    (let* ((seeds (mapcar #'cons '("first seed" "second seed") (collector-seeds collector)))
           (hidden (append seeds (list-states collector))))
      (flet ((search-after (name question hidden)
               (apply #'make-leftover name question hidden *stops*)))
        (list (search-after "Random::gather alone" (probe-source (subseq samples 0 700)) seeds)
              (search-after "Random::open alone" (probe-source samples) hidden)
              (search-after "Random::fill" (probe-source samples "s") hidden))))))

(add-group (make-group "random_source"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers))
