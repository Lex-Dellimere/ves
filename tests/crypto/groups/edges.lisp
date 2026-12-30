;;;; Sizes, sums and numbers at the edges that no published vector reaches, against small models.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :cbor (merge-pathnames "../models/cbor.lisp" *load-truename*))
(require :counter (merge-pathnames "../models/counter.lisp" *load-truename*))
(require :modular (merge-pathnames "../models/modular.lisp" *load-truename*))
(require :noise-limits (merge-pathnames "../models/noise_limits.lisp" *load-truename*))
(require :poly-1305 (merge-pathnames "../models/poly_1305.lisp" *load-truename*))
(require :window (merge-pathnames "../models/window.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../models/openssl_codes.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))

(defpackage :edges-group
  (:use :cl :octets :questions :groups :counter :modular :noise-limits :poly-1305 :window
        :seeded-random :openssl-ciphers :openssl-codes :openssl-digests))

(in-package :edges-group)

(defconstant +poly-1305+ 1)
(defconstant +cha-cha-20+ 2)
(defconstant +long-seal+ 3)
(defconstant +hkdf+ 4)
(defconstant +hmac+ 5)
(defconstant +count+ 6)
(defconstant +check-window+ 7)
(defconstant +check-samples+ 8)
(defconstant +read-nonce+ 9)
(defconstant +sha-256+ 10)
(defconstant +write-cbor+ 11)

(defconstant +largest-step+ #x0FFFFFFF)

(defparameter *sizes-around-blocks* '(0 1 55 56 63 64 65))

(defun list-around (number)
  (list (1- number) number (1+ number)))

(defun make-code-key (factor mask)
  (join-octets (write-little factor 16) (write-little mask 16)))

(defun ask-for-code (name key message &rest parts)
  (make-question name +poly-1305+ (list* key message parts) (compute-poly-1305 key message)))

(defparameter *masks* (list 0 1 (- (expt 2 128) 5) (1- (expt 2 128))))

(defparameter *factors*
  (list 0 1 2 4 5 (expt 2 26) (expt 2 52) (1- (expt 2 124)) (1- (expt 2 128))))

(defparameter *plain-messages*
  (loop for filler in '(0 #xFF)
        append (loop for size in '(0 1 15 16 17 32 48)
                     collect (make-octets size filler))))

(defun list-codes-of-plain-messages ()
  (loop for factor in *factors*
        append (loop for mask in *masks*
                     for key = (make-code-key factor mask)
                     append (loop for message in *plain-messages*
                                  for name = (format nil "Poly1305 factor ~(~X~), ~D bytes"
                                                     factor (length message))
                                  collect (ask-for-code name key message)))))

(defun draw-block (source)
  (let ((drawn (draw-bits source 128)))
    (choose source (list 0 (1- (expt 2 128)) drawn))))

(defun make-message-for (source total factor)
  "A message whose sum under a factor is the given number before the last reduction."
  (loop with inverse = (invert-modulo factor +prime+)
        with blocks = '()
        with reached = 0
        for needed = (mod (- (* total inverse) reached) +prime+)
        until (and blocks (<= (expt 2 128) needed (1- (expt 2 129))))
        do (push (draw-block source) blocks)
           (setf reached (mod (* (+ reached (first blocks) (expt 2 128)) factor) +prime+))
        finally (push (- needed (expt 2 128)) blocks)
                (return (join-list (loop for block in (reverse blocks)
                                         collect (write-little block 16))))))

(defun list-totals ()
  (append (loop for total from (- +prime+ 8) below +prime+
                collect total)
          (loop for total below 8
                collect total)
          (list (1- (expt 2 128)) (expt 2 128) (expt 2 129))
          (loop for place in '(32 64 96)
                append (loop for gap in (list 1 (expt 2 31) (1- (expt 2 32)))
                             collect (- (expt 2 130) 1 (ash gap place))))))

(defun list-codes-of-totals (source)
  (loop for factor in '(1 2 4)
        append (loop for total in (list-totals)
                     for message = (make-message-for source total factor)
                     for name = (format nil "Poly1305 total ~D, factor ~D" total factor)
                     append (loop for mask in *masks*
                                  for key = (make-code-key factor mask)
                                  collect (ask-for-code name key message)))))

(defun list-messages-in-parts (source)
  "Messages that arrive in pieces, so that whole blocks follow a block that is partly full."
  (loop for index below 150
        for message = (draw-bytes source (draw-below source 400))
        for key = (draw-bytes source 32)
        for sizes = (choose-many source '(1 15 16 17 31 33 63 64 65 129) (mod index 6))
        for parts = (apply #'octets sizes)
        for name = (format nil "in parts of [~{~D~^, ~}], ~D bytes" sizes (length message))
        collect (ask-for-code (format nil "Poly1305 ~A" name) key message parts)
        collect (make-question (format nil "SHA-256 ~A" name)
                               +sha-256+
                               (list #() message parts)
                               (compute-digest "SHA256" message))))

(defun ask-for-stream (source size first)
  (let* ((key (draw-bytes source 32))
         (nonce (draw-bytes source 12))
         (message (draw-bytes source size))
         (start (join-octets (write-little first 4) nonce)))
    (make-question (format nil "ChaCha20 ~D bytes from block ~D" size first)
                   +cha-cha-20+
                   (list key nonce (write-wide first) message)
                   (encrypt-octets "ChaCha20" key start message))))

(defun list-streams (source)
  (loop for size in '(0 1 63 64 65 1023 1024 1025 16384 16385 60000)
        append (loop for first in (list 0 1 (- (expt 2 32) 1000))
                     collect (ask-for-stream source size first))))

(defun make-long-message ()
  "What the program fills its long message with."
  (let ((message (make-octets 200000)))
    (dotimes (index (length message) message)
      (setf (aref message index) (ldb (byte 8 0) (* index 7))))))

(defun list-long-seals (source)
  (loop with whole = (make-long-message)
        for (size extra-size) in '((0 0) (1 1) (15 16) (16 17) (65535 0) (65536 3) (65537 65535)
                                   (200000 60000))
        for key = (draw-bytes source 32)
        for nonce = (draw-bytes source 12)
        for extra = (draw-bytes source extra-size)
        for made = (seal-message "ChaCha20-Poly1305" key nonce extra (subseq whole 0 size))
        collect (make-question (format nil "ChaCha20-Poly1305 seal ~D bytes with ~D beside them"
                                       size extra-size)
                               +long-seal+
                               (list key nonce (write-wide size) extra)
                               (join-octets (subseq made size)
                                            (compute-digest "SHA256" (subseq made 0 size))))))

(defun list-derived-keys (source)
  (loop for size in '(0 1 31 32 33 64 255 256 257 1000 4096 8128 8129 8160)
        for secret = (draw-bytes source 22)
        for salt = (draw-bytes source (mod size 80))
        for label = (draw-bytes source (1+ (mod size 70)))
        collect (make-question (format nil "HKDF ~D bytes" size)
                               +hkdf+
                               (list secret salt label (write-wide size))
                               (derive-key "SHA256" secret salt label size))))

(defun ask-for-hmac (source key-size size)
  "A right code and one with a wrong bit."
  (let* ((key (draw-bytes source key-size))
         (message (draw-bytes source size))
         (code (compute-hmac "SHA256" key message))
         (wrong (flip-bit code (* 8 (draw-below source 32))))
         (name (format nil "HMAC ~D bytes under a key of ~D" size key-size)))
    (list (make-question name +hmac+ (list key message code) (join-octets code #(1)))
          (make-question (format nil "~A, wrong code" name)
                         +hmac+ (list key message wrong) (join-octets code #(0))))))

(defun list-hmac-codes (source)
  (loop for key-size in (append *sizes-around-blocks* (list-around 32) (list-around 128))
        append (loop for size in *sizes-around-blocks*
                     append (ask-for-hmac source key-size size))))

(defun draw-clock (source stored step count)
  "Most of these numbers lie near the stored one."
  (let ((near (loop repeat count
                    for number = (+ stored (draw-range source -20 (max 80 step)))
                    collect (max 0 (min +last+ number)))))
    (loop for least in near
          collect (if (< (draw-fraction source) 0.9d0)
                      least
                      (draw-below source +last+)))))

(defun clamp-step (step)
  (max 1 (min step +largest-step+)))

(defun ask-about-counter (name events clock stored step jump)
  "events is a list of letters. The program takes the nearest step that a counter may have."
  (make-question name
                 +count+
                 (list (encode-text (coerce events 'string)) (write-wide stored step jump)
                       (apply #'write-wide clock))
                 (join-octets (octets (if (plusp stored) 1 0))
                              (run-events (make-counter stored (clamp-step step) jump)
                                          events
                                          clock))))

(defun ask-for-numbers (source index)
  (let* ((count (draw-range source 1 60))
         (events (choose-many source "nqprbg" count '(8 8 4 1 1 2)))
         (stored (choose source (list 0 1 7 (- (expt 2 32) 3) (- +last+ 30) (- +last+ 1) +last+)))
         (step (choose source '(1 2 5 100 1000 200000)))
         (jump (choose source (list 0 3 40 +last+)))
         (clock (draw-clock source stored step count)))
    (ask-about-counter (format nil "counter ~D ~A" index (coerce events 'string))
                       events clock stored step jump)))

(defun list-counted-numbers (source)
  (loop for index below 400
        collect (ask-for-numbers source index)))

(defun ask-for-limit (step)
  "While the flash is broken, only the numbers below the stored limit are given."
  (let ((limit (clamp-step step)))
    (ask-about-counter (format nil "limit after a step of ~D" step)
                       (coerce "nbnn" 'list)
                       (list 0 0 (1- limit) limit)
                       0 step +last+)))

(defun ask-for-half (step)
  "A broken flash is no trouble to prepare until half a step is left."
  (let ((place (- step (floor step 2))))
    (ask-about-counter (format nil "half of a step of ~D" step)
                       (coerce "nbnpnpgp" 'list)
                       (list 0 0 (- place 2) 0 (1- place) 0 0 0)
                       0 step +last+)))

(defun list-limits-of-steps ()
  (append (mapcar #'ask-for-limit
                  (list 0 1 2 (1- +largest-step+) +largest-step+ (1+ +largest-step+)))
          (mapcar #'ask-for-half (list 5 1000 200000 +largest-step+))))

(defun list-names-in-nonces (source)
  "The nonce of SP 800-38D section 8.2.1, and what a receiver reads back from it."
  (append (loop for number in (list 0 1 255 256 (1- (expt 2 32)) (expt 2 32) (expt 2 56)
                                    (expt 2 63) (- +last+ 1))
                for sender = (draw-bytes source 4)
                for nonce = (join-octets sender (write-wide number))
                collect (make-question (format nil "nonce ~D" number)
                                       +read-nonce+
                                       (list sender (write-wide number))
                                       (join-octets nonce nonce)))
          (list (make-question "nonce past the last number"
                               +read-nonce+
                               (list (make-octets 4) (write-wide +last+))
                               (encode-text "-")))))

(defparameter *small-numbers* '(0 1 22 23 24 25 254 255 256 #x1234 65535))

(defparameter *large-numbers* (list 65536 #x12345678 (1- (expt 2 32))))

(defun list-cbor-heads ()
  (loop for (work kind numbers) in (list (list 0 0 (append *small-numbers* *large-numbers*))
                                         (list 1 4 *small-numbers*)
                                         (list 5 5 *small-numbers*))
        append (loop for number in numbers
                     collect (make-question (format nil "CBOR head ~D of ~D" kind number)
                                            +write-cbor+
                                            (list (octets work) (write-wide number))
                                            (cbor:encode-head kind number)))))

(defun list-negative-numbers ()
  (loop for number in (rest (append *small-numbers* *large-numbers*))
        collect (make-question (format nil "CBOR of -~D" number)
                               +write-cbor+
                               (list #(6) (write-wide number))
                               (cbor:encode-value (- number)))))

(defun ask-for-cbor-text (kind size)
  "The sheet of the program holds 128 bytes and drops the rest."
  (let* ((text (make-range size 1))
         (whole (join-octets (cbor:encode-head kind size) text)))
    (make-question (format nil "CBOR ~D bytes of ~D" size kind)
                   +write-cbor+
                   (list (octets kind) (write-wide 0) text)
                   (subseq whole 0 (min 128 (length whole))))))

(defun list-written-in-cbor ()
  (append (list-cbor-heads)
          (list-negative-numbers)
          (loop for kind in '(2 3)
                append (loop for size in '(0 1 22 23 24 25 100 125 126 127 128)
                             collect (ask-for-cbor-text kind size)))
          (list (make-question "CBOR nothing"
                               +write-cbor+
                               (list #(4) (write-wide 0))
                               (cbor:encode-value :null)))))

(defun list-taken-twice (window numbers)
  "Each answer of the window two times, since the program asks before it takes a number."
  (apply #'octets (loop for number in numbers
                        for answer = (if (take-number window number) 1 0)
                        collect answer
                        collect answer)))

(defun ask-after (numbers title highest)
  (let ((asked (append numbers
                       (list (max 0 (1- highest)) highest (min +last+ (1+ highest))))))
    (make-question (format nil "window ~A after ~D" title highest)
                   +check-window+
                   (list (apply #'write-wide asked) (write-wide highest))
                   (list-taken-twice (start-window-at highest) asked))))

(defun list-windows ()
  (loop for numbers in (list '(0 0 1 1) '(0 63 0 64 1 0) '(63 0 0) '(64 0 1)
                             (list +last+ +last+ 0))
        for title = (format nil "[~{~D~^, ~}]" numbers)
        collect (make-question (format nil "new window ~A" title)
                               +check-window+
                               (list (apply #'write-wide numbers))
                               (list-taken-twice (make-window) numbers))
        append (loop for highest in (list 0 1 63 64 1000 +last+)
                     collect (ask-after numbers title highest))))

(defun ask-about-samples (name samples quality limits &optional (mark #()))
  (let ((healthy (list-healthy (coerce samples 'vector) limits)))
    (make-question name
                   +check-samples+
                   (list (join-list (mapcar #'write-wide samples)) (make-octets quality) mark)
                   (map 'octets (lambda (answer) (if answer 1 0)) healthy))))

(defun ask-about-wide-samples (source name maker)
  (let* ((limits (find-limits-of-words 8))
         (samples (loop repeat 1500
                        collect (funcall maker)))
         (rest (draw-below source (+ (limits-most-in-a-row limits) 2)))
         (last (first (last samples))))
    (ask-about-samples (format nil "samples ~A" name)
                       (append samples (make-list rest :initial-element last))
                       8
                       limits)))

(defun list-wide-samples (source)
  "Samples of 32 bits, which may differ only above their lowest byte."
  (list (ask-about-wide-samples source "that differ in the highest byte"
                                (lambda () (ash (draw-below source 256) 24)))
        (ask-about-wide-samples source "that differ in the second byte"
                                (lambda () (ash (draw-below source 256) 8)))
        (ask-about-wide-samples source "that differ everywhere"
                                (lambda () (draw-bits source 32)))))

(defstruct noise
  "others are the samples beside 7. mark tells the program that samples are single bits."
  name window others mark find-limits qualities)

(defparameter *kinds-of-noise*
  (list (make-noise :name "bits" :window 1024 :others #(8) :mark #(1)
                    :find-limits #'find-limits-of-bits :qualities 10)
        (make-noise :name "words" :window 512 :mark #()
                    :others (coerce (loop for number from 100 below 300
                                          collect number)
                                    'vector)
                    :find-limits #'find-limits-of-words :qualities 8)))

(defun find-other (noise index)
  (let ((others (noise-others noise)))
    (aref others (mod index (length others)))))

(defun spread-samples (noise count)
  "One window in which its first sample, 7, comes count times and never often in a row."
  (loop with window = (noise-window noise)
        for index below window
        collect (if (< (mod (* index count) window) count)
                    7
                    (find-other noise index))))

(defun list-good-samples (noise)
  "The samples that a source has to give before its noise counts."
  (loop for index below 1024
        collect (if (and (string= (noise-name noise) "bits") (oddp index))
                    7
                    (find-other noise index))))

(defun list-samples-at-cutoff (noise quality)
  "A source that stays one below a cutoff and then reaches it."
  (let* ((limits (funcall (noise-find-limits noise) quality))
         (row (limits-most-in-a-row limits))
         (count (limits-most-in-a-window limits))
         (good (list-good-samples noise))
         (end (subseq good 0 9))
         (other (list (find-other noise 0))))
    (flet ((ask (name &rest parts)
             (ask-about-samples (format nil "cutoff ~A for ~A of quality ~D"
                                        name (noise-name noise) quality)
                                (append good (apply #'append parts) end)
                                quality limits (noise-mark noise))))
      (list (ask "in a row"
                 other (make-list (1- row) :initial-element 7) other
                 (make-list row :initial-element 7))
            (ask "in a window"
                 (spread-samples noise (1- count)) (spread-samples noise count))))))

(defun list-cutoffs ()
  (loop for noise in *kinds-of-noise*
        append (loop for quality from 1 to (noise-qualities noise)
                     append (list-samples-at-cutoff noise quality))))

(defun list-questions ()
  (let ((source (make-chance 3)))
    (append (list-codes-of-plain-messages)
            (list-codes-of-totals source)
            (list-streams source)
            (list-long-seals source)
            (list-derived-keys source)
            (list-hmac-codes source)
            (list-counted-numbers source)
            (list-limits-of-steps)
            (list-windows)
            (list-wide-samples source)
            (list-cutoffs)
            (list-names-in-nonces source)
            (list-messages-in-parts source)
            (list-written-in-cbor))))

(add-group (make-group "edges" :list-questions #'list-questions))
