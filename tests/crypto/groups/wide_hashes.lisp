;;;; SHA-512, SHA-384, SHA-3, SHAKE and cSHAKE128 against NIST's files and OpenSSL.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../vectors.lisp" *load-truename*))
(require :keccak (merge-pathnames "../models/keccak.lisp" *load-truename*))
(require :kept-states (merge-pathnames "../models/kept_states.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))

(defpackage :wide-hashes-group
  (:use :cl :octets :questions :groups :vectors :kept-states :seeded-random :openssl-digests)
  (:import-from :keccak #:compute-cshake-128))

(in-package :wide-hashes-group)

(defstruct works
  "One hash: its name in the questions, at OpenSSL and in the files of NIST, the number of the
first of its works, and its rate."
  title digest file first rate)

(defparameter *sha-512* (make-works :title "sha512" :digest "SHA512" :file "SHA512" :first 1))

(defparameter *sha-384* (make-works :title "sha384" :digest "SHA384" :file "SHA384" :first 5))

(defparameter *sha-3-256*
  (make-works :title "sha3_256" :digest "SHA3-256" :file "SHA3_256" :first 10 :rate 136))

(defparameter *sha-3-512*
  (make-works :title "sha3_512" :digest "SHA3-512" :file "SHA3_512" :first 15 :rate 72))

(defparameter *shake-128*
  (make-works :title "shake_128" :digest "SHAKE128" :file "SHAKE128" :first 20 :rate 168))

(defparameter *shake-256*
  (make-works :title "shake_256" :digest "SHAKE256" :file "SHAKE256" :first 30 :rate 136))

(defconstant +cshake-128+ 40)

(defconstant +drop-sha-512+ 50)
(defconstant +keep-sha-512+ 51)
(defconstant +drop-sha-3+ 52)
(defconstant +keep-sha-3+ 53)
(defconstant +drop-shake+ 54)
(defconstant +keep-shake+ 55)

(defun find-work (works kind)
  "splits asks for every split of the message, again for a hasher that is used again, and reads for
every split of the output."
  (+ (works-first works)
     (ecase kind
       (:hash 0)
       (:bytes 1)
       (:splits 2)
       ((:again :reads) 3))))

(defun make-message-of (size)
  (draw-bytes (make-chance size) size))

(defun hash-message (works message)
  (compute-digest (works-digest works) message))

(defun make-stream (works message size)
  (compute-stream (works-digest works) message size))

(defun find-message (block)
  "The message of a block, cut to its length in bits. An empty one is written as 00."
  (let ((message (find-octets block "Msg"))
        (bits (find-field block "Len")))
    (if bits
        (subseq message 0 (floor (parse-integer bits) 8))
        message)))

(defun ask-in-both-ways (works name fields wanted)
  (list (make-question name (find-work works :hash) fields wanted)
        (make-question (format nil "~A by bytes" name) (find-work works :bytes) fields wanted)))

(defun list-blocks-of (works part)
  "Pairs of a name and a block, for each block with a message."
  (loop with file = (format nil "~A~A" (works-file works) part)
        for block in (find-nist-blocks (format nil "~A.rsp" file))
        for index from 0
        when (find-field block "Msg")
          collect (list (format nil "~A ~D" file index) block)))

(defun list-published (works)
  (loop for part in '("ShortMsg" "LongMsg")
        append (loop for (name block) in (list-blocks-of works part)
                     append (ask-in-both-ways works name
                                              (list (find-message block))
                                              (find-octets block "MD")))))

(defun write-size (size)
  (write-little size 2))

(defun list-published-streams (works)
  (loop for part in '("ShortMsg" "VariableOut")
        append (loop for (name block) in (list-blocks-of works part)
                     for wanted = (find-octets block "Output")
                     append (ask-in-both-ways works name
                                              (list (find-message block)
                                                    (write-size (length wanted)))
                                              wanted))))

(defun list-every-split (works limit)
  "Messages of every size below the limit."
  (loop for size below limit
        for message = (make-message-of size)
        collect (make-question (format nil "~A of ~D bytes, every split" (works-title works) size)
                               (find-work works :splits)
                               (list message)
                               (hash-message works message))))

(defun list-used-again (works)
  "A hasher that took and gave another message, and then dropped one."
  (loop for size in '(0 1 71 72 73 111 112 127 128 129 135 136 137 300)
        for message = (make-message-of size)
        collect (make-question (format nil "~A of ~D bytes, used again" (works-title works) size)
                               (find-work works :again)
                               (list message)
                               (hash-message works message))))

(defun find-works-of (digest)
  (find digest (list *sha-3-256* *sha-3-512* *shake-128* *shake-256*)
        :key #'works-digest :test #'string=))

(defun list-examples ()
  (loop for block in (find-nist-blocks "SHA3Examples.rsp")
        for digest = (find-field block "Name")
        for wanted = (find-octets block "Out")
        collect (make-question (format nil "NIST example ~A of ~A bits"
                                       digest (find-field block "Len"))
                               (find-work (find-works-of digest) :hash)
                               (list (find-message block) (write-size (length wanted)))
                               wanted)))

(defun ask-for-streams (works message)
  "A stream of 300 bytes for the message, and one as long as the message for a fixed text."
  (let* ((size (length message))
         (title (works-title works))
         (work (find-work works :hash))
         (text (encode-text "output")))
    (list (make-question (format nil "~A of ~D" title size)
                         work
                         (list message (write-size 300))
                         (make-stream works message 300))
          (make-question (format nil "~A gives ~D" title size)
                         work
                         (list text (write-size size))
                         (make-stream works text size)))))

(defun list-every-length ()
  "Messages and outputs of every length from 0 to 300 bytes."
  (loop for size to 300
        for message = (make-message-of size)
        append (loop for works in (list *sha-3-256* *sha-3-512*)
                     collect (make-question (format nil "~A of ~D" (works-digest works) size)
                                            (find-work works :hash)
                                            (list message)
                                            (hash-message works message)))
        append (ask-for-streams *shake-128* message)
        append (ask-for-streams *shake-256* message)))

(defun list-stream-splits (works)
  (let ((rate (works-rate works))
        (title (works-title works))
        (text (encode-text "output")))
    (append (loop for size to (* 2 rate)
                  for message = (make-message-of size)
                  collect (make-question (format nil "~A of ~D bytes, every split" title size)
                                         (find-work works :splits)
                                         (list message)
                                         (make-stream works message 32)))
            (list (make-question (format nil "~A, every split of the output" title)
                                 (find-work works :reads)
                                 (list text)
                                 (make-stream works text (+ (* 2 rate) 8)))))))

(defun list-customized-examples ()
  (loop for block in (find-nist-blocks "CSHAKE128Examples.rsp")
        for wanted = (find-octets block "Out")
        collect (make-question (format nil "NIST example ~A" (find-field block "Sample"))
                               +cshake-128+
                               (list (find-octets block "Msg") (write-size (length wanted))
                                     (find-octets block "N") (find-octets block "S"))
                               wanted)))

(defun customize (name customization)
  (let ((message (encode-text "message")))
    (make-question (format nil "cSHAKE128 ~D ~D" (length name) (length customization))
                   +cshake-128+
                   (list message (write-size 200) name customization)
                   (compute-cshake-128 message 200 name customization))))

(defun list-customized ()
  (loop with nothing = (make-octets 0)
        for size in '(0 1 30 31 32 33 161 162 163 164 165 166 168 330 8191 8192 9000)
        for text = (make-message-of size)
        collect (customize nothing text)
        collect (customize text nothing)
        collect (customize (encode-text "KMAC") text)))

(defun list-questions ()
  (append (list-published *sha-512*)
          (list-published *sha-384*)
          (list-every-split *sha-512* 257)
          (list-every-split *sha-384* 257)
          (list-used-again *sha-512*)
          (list-used-again *sha-384*)
          (list-used-again *sha-3-256*)
          (list-used-again *sha-3-512*)
          (list-published *sha-3-256*)
          (list-published *sha-3-512*)
          (list-published-streams *shake-128*)
          (list-published-streams *shake-256*)
          (list-examples)
          (list-every-length)
          (list-every-split *sha-3-256* 273)
          (list-every-split *sha-3-512* 145)
          (list-stream-splits *shake-128*)
          (list-stream-splits *shake-256*)
          (list-customized-examples)
          (list-customized)))

(defun make-hash-secret (name work size &rest fields)
  "A secret message of so many bytes, with more fields behind it."
  (make-secret name
               (lambda (filling)
                 (apply #'make-probe work (make-filling size filling) fields))))

(defun list-secrets ()
  (list (make-hash-secret "SHA-512" (find-work *sha-512* :hash) 200)
        (make-hash-secret "SHA-384" (find-work *sha-384* :hash) 200)
        (make-hash-secret "SHA3-256" (find-work *sha-3-256* :hash) 150)
        (make-hash-secret "SHA3-512" (find-work *sha-3-512* :hash) 100)
        (make-hash-secret "SHAKE128" (find-work *shake-128* :hash) 170 (write-size 340))
        (make-hash-secret "SHAKE128 by bytes" (find-work *shake-128* :bytes) 170 (write-size 340))
        (make-hash-secret "SHAKE256" (find-work *shake-256* :hash) 170 (write-size 280))
        (make-hash-secret "cSHAKE128" +cshake-128+ 170
                          (write-size 32) #() (encode-text "purpose"))))

(defun list-sha-512-leftovers (message)
  (let ((parts (make-sha-512-parts message)))
    (list (make-leftover "SHA-512"
                         (make-probe +keep-sha-512+ message)
                         (append parts (list (cons "digest" (hash-message *sha-512* message))))
                         "run_sha_512_kept_back")
          (make-leftover "SHA-512 dropped"
                         (make-probe +drop-sha-512+ message)
                         (find-parts parts "message" "schedule 0" "state 0")
                         "run_sha_512_dropped"))))

(defun list-sha-3-leftovers (message)
  (let ((kept (make-sponge-parts message 72 #x06 64))
        (dropped (make-sponge-parts message 136 #x06 32)))
    (list (make-leftover "SHA3-512"
                         (make-probe +keep-sha-3+ message)
                         (append kept (list (cons "digest" (hash-message *sha-3-512* message))))
                         "run_sha_3_kept_back")
          (make-leftover "SHA3-256 dropped"
                         (make-probe +drop-sha-3+ message)
                         (find-parts dropped "message" "state 0" "state 0 parted")
                         "run_sha_3_dropped"))))

(defun list-shake-leftovers (message)
  (multiple-value-bind (parts stream) (make-sponge-parts message 168 #x1F 200)
    (list (make-leftover "SHAKE128"
                         (make-probe +keep-shake+ message)
                         (append parts (list (cons "stream" stream)))
                         "run_shake_128_kept_back")
          (make-leftover "SHAKE128 dropped"
                         (make-probe +drop-shake+ message)
                         (find-parts parts "message" "state 0" "state 0 parted")
                         "run_shake_128_dropped"))))

(defun list-leftovers (mark)
  "These works end the program at once, so no later call covers what is left."
  (let ((message (funcall mark 200 1)))
    (append (list-sha-512-leftovers message)
            (list-sha-3-leftovers message)
            (list-shake-leftovers message))))

(defun measure-input (name work rate)
  (measure-per-octet name
                     (lambda (size) (make-probe work (make-octets size)))
                     rate
                     (* 3 rate)))

(defun measure-stream (name works)
  (measure-per-octet name
                     (lambda (size)
                       (make-probe (find-work works :hash) (encode-text "seed") (write-size size)))
                     (works-rate works)
                     (* 3 (works-rate works))))

(defun list-speeds ()
  (list (measure-input "SHA-512" (find-work *sha-512* :hash) 128)
        (measure-input "SHA3-256" (find-work *sha-3-256* :hash) (works-rate *sha-3-256*))
        (measure-input "SHAKE128 input" +keep-shake+ (works-rate *shake-128*))
        (measure-stream "SHAKE128 stream" *shake-128*)))

(add-group (make-group "wide_hashes"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers
                       :list-speeds #'list-speeds))
