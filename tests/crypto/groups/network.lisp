;;;; IEEE 802.1AE frames against the vectors of the 802.1 group and a model on OpenSSL's AES.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :window (merge-pathnames "../models/window.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))

(defpackage :network-group
  (:use :cl :octets :questions :groups :window :seeded-random :openssl-ciphers))

(in-package :network-group)

(defconstant +send+ 1)
(defconstant +take+ 2)
(defconstant +associate+ 3)

(defconstant +has-name+ #x20)
(defconstant +is-end+ #x40)
(defconstant +hides+ #x0C)

(defconstant +tag-size+ 16)

(defstruct link
  "One sender under one key. association is a number from 0 to 3."
  key addresses channel association)

;;; vectors/SOURCES.md names the source of these.
(defstruct (vector-link (:conc-name published-))
  addresses channel number association keys)

(defparameter *first*
  (make-vector-link
   :addresses "d609b1f056637a0d46df998d" :channel "12153524c0895e81"
   :number #xB2C28465 :association 2
   :keys '("ad7a2bd03eac835a6f620fdcb506b345"
           "e3c08a8f06c6e3ad95a70557b23f75483ce33021a9c72b7025666204c69c0b72")))

(defparameter *second*
  (make-vector-link
   :addresses "e20106d7cd0df0761e8dcd3d" :channel "f0761e8dcd3d0001"
   :number #x76D457ED :association 0
   :keys '("071b113b0ca743fecccf3d051f737382"
           "691d3ee909d7f54167fd1ca0b5d769081f2bde1aee655fdbab80bd5295ae6be7")))

(defparameter *third*
  (make-vector-link
   :addresses "84c5d513d2aaf6e5bbd27277" :channel "7cfde9f9e33724c6"
   :number #x8932D612 :association 3
   :keys '("013fe00b5f11be7f866d0cbbc55a7a90"
           "83c093b58de7ffe1c0da926ac43fb3609ac1c80fee1b624497ef942e2f79a823")))

(defparameter *published*
  (list (list "2.1" *first* +has-name+ 40 "0001"
              '("f09478a9b09007d06f46e9b6a1da25dd" "2f0bc5af409e06d609ea8b7d0fa5ea50"))
        (list "2.2" *first* (logior +has-name+ +hides+) 46 "0002"
              '("4f8d55e7d3f06fd5a13c0c29b9d5b880" "5ca597cdbb3edb8d1a1151ea0af7b436"))
        (list "2.3" *second* +is-end+ 46 "0003"
              '("0c017bc73b227dfcc9bafa1c41acc353" "35217c774bbc31b63166bcf9d4abed07"))
        (list "2.4" *second* (logior +is-end+ +hides+) 40 "0004"
              '("d6a5284f4a6d3fe22a5d6c2b960494c3" "12af39c2d1fdc2051f8b7b3c9d397ef2"))
        (list "2.6" *third* (logior +has-name+ +hides+) 47 "0006"
              '("bfd310a4837c816ccfa5ac23ab003988" nil)))
  "The title, the link, the flags, the size of the data, its last bytes and the tag for each key.")

(defparameter *data* (join-octets (parse-hex "08000f10") (make-range 43 #x11)))

(defun has-flag (flags flag)
  (logtest flags flag))

(defun seal-frame (link number flags data)
  (let* ((channel (link-channel link))
         (short-size (if (< (length data) 48) (length data) 0))
         (nonce (join-octets channel (write-big number 4)))
         (cipher (name-aes (link-key link) "GCM"))
         (header (join-octets (link-addresses link)
                              #(#x88 #xE5)
                              (vector (logior flags (link-association link)) short-size)
                              (write-big number 4)
                              (if (has-flag flags +has-name+) channel #()))))
    (if (has-flag flags +hides+)
        (join-octets header (seal-message cipher (link-key link) nonce header data))
        (let ((open (join-octets header data)))
          (join-octets open (seal-message cipher (link-key link) nonce open #()))))))

(defun make-room (addresses data)
  "A frame before it is sent, with room for the header and the tag."
  (join-octets addresses (make-octets 16) data (make-octets +tag-size+)))

(defun list-link-fields (link)
  (list (link-key link) (join-octets (link-channel link) (vector (link-association link)))))

(defun ask-to-send (name link hides stored frame wanted &key skips)
  (destructuring-bind (key form) (list-link-fields link)
    (make-question name
                   +send+
                   (list key
                         (join-octets form (vector (if hides 1 0) (if skips 1 0)))
                         (write-big stored 8)
                         frame)
                   wanted)))

(defun ask-to-take (name link last frames wanted)
  (destructuring-bind (key form) (list-link-fields link)
    (let ((sent (loop for frame in frames
                      collect (write-big (length frame) 2)
                      collect frame)))
      (make-question name +take+ (list key form (write-big last 8) (join-list sent)) wanted))))

(defun mark-sent (frame)
  (join-octets #(1) frame))

(defun mark-refused (frame)
  (join-octets #(0) frame))

(defun mark-opened (frame data flags &optional (padding (make-octets 0)))
  "What the program answers for a frame that opens."
  (let ((first (if (has-flag flags +has-name+) 28 20)))
    (join-octets (vector first)
                 (write-big (length data) 2)
                 (subseq frame 0 first)
                 data
                 (subseq frame (+ first (length data)))
                 padding)))

(defun check-tag (title frame tag)
  (when tag
    (unless (string= tag (print-hex (subseq frame (- (length frame) +tag-size+))))
      (error "the model differs from vector ~A" title))))

(defun list-vector-questions (vector published-key tag)
  (destructuring-bind (title published flags size ending tags) vector
    (declare (ignore tags))

    (let* ((link (make-link :key (parse-hex published-key)
                            :addresses (parse-hex (published-addresses published))
                            :channel (parse-hex (published-channel published))
                            :association (published-association published)))
           (number (published-number published))
           (data (join-octets (subseq *data* 0 size) (parse-hex ending)))
           (whole (seal-frame link number flags data))
           (name (format nil "802.1AE ~A, key ~D" title (length (link-key link)))))
      (check-tag title whole tag)

      (append (list (ask-to-take (format nil "~A in" name) link (1- number) (list whole)
                                 (mark-opened whole data flags))
                    (ask-to-take (format nil "~A again" name) link number (list whole)
                                 (mark-refused whole)))
              (when (has-flag flags +has-name+)
                (list (ask-to-send (format nil "~A out" name) link (has-flag flags +hides+) number
                                   (make-room (link-addresses link) data) (mark-sent whole))))))))

(defun list-published ()
  (loop for vector in *published*
        append (loop for key in (published-keys (second vector))
                     for tag in (sixth vector)
                     append (list-vector-questions vector key tag))))

(defparameter *data-sizes* '(2 3 16 46 47 48 49 64 200 1500 9000))

(defun draw-key (source index)
  "A key of 16 bytes for an even index and of 32 for an odd one."
  (draw-bytes source (if (evenp index) 16 32)))

(defun list-drawn-sending (source)
  (loop for index below 88
        for hides = (plusp (mod index 3))
        for flags = (if hides (logior +has-name+ +hides+) +has-name+)
        for link = (let* ((key (draw-key source index))
                          (addresses (draw-bytes source 12)))
                     (make-link :key key :addresses addresses :channel (draw-bytes source 8)
                                :association (mod index 4)))
        for data = (draw-bytes source (elt *data-sizes* (mod index 11)))
        for stored = (choose source (list 0 1 (expt 2 31) (1- (expt 2 32))))
        for whole = (seal-frame link (max stored 1) flags data)
        collect (ask-to-send (format nil "Ethernet out ~D" index) link hides stored
                             (make-room (link-addresses link) data) (mark-sent whole))))

(defun list-refused-sending ()
  (loop with link = (make-link :key (make-octets 16) :channel (make-octets 8) :association 0)
        for (name stored size skips) in `(("too short" 0 45 nil)
                                          ("empty" 0 0 nil)
                                          ("numbers run out" ,(expt 2 32) 100 nil)
                                          ("before prepare" 0 100 t))
        append (loop for hides in '(nil t)
                     for title = (format nil "Ethernet ~A ~D" name (if hides 1 0))
                     for frame = (make-octets size)
                     collect (ask-to-send title link hides stored frame (mark-refused frame)
                                          :skips skips))))

(defun draw-number (source window)
  (let ((number (+ (window-highest window) (draw-range source -70 6))))
    (min (max 0 number) (1- (expt 2 32)))))

(defun draw-received (source link window)
  "Gives a frame, and the answer to it."
  (let* ((number (draw-number source window))
         (form (choose source (list +has-name+ +is-end+ 0)))
         (flags (logior form (choose source (list 0 +hides+))))
         (data (draw-bytes source (choose source '(2 20 47 48 100))))
         (sender (copy-link link))
         (sealed (progn
                   (setf (link-addresses sender) (draw-bytes source 12))
                   (seal-frame sender number flags data)))
         (padding (make-octets (if (< (length data) 48) (choose source '(0 7)) 0)))
         (whole (join-octets sealed padding)))
    (cond ((zerop (draw-below source 4))
           (let ((damaged (draw-damaged source whole (length sealed))))
             (values damaged (mark-refused damaged))))
          ((take-number window number)
           (values whole (mark-opened sealed data flags padding)))
          (t (values whole (mark-refused whole))))))

(defun ask-for-many-frames (source index)
  (let* ((link (let ((key (draw-key source index)))
                 (make-link :key key :channel (draw-bytes source 8) :association (mod index 4))))
         (last (choose source (list 0 100 (expt 2 31) (- (expt 2 32) 40))))
         (window (start-window-at last))
         (frames '())
         (answers '()))
    (loop repeat 14
          do (multiple-value-bind (frame answer) (draw-received source link window)
               (push frame frames)
               (push answer answers)))

    (ask-to-take (format nil "Ethernet in ~D" index) link last (reverse frames)
                 (join-list (reverse answers)))))

(defun list-receiving (source)
  (loop for index below 80
        collect (ask-for-many-frames source index)))

(defun refuse-frame (name link frame)
  (ask-to-take (format nil "Ethernet ~A" name) link 0 (list frame) (mark-refused frame)))

(defun rename-channel (link channel)
  (let ((other (copy-link link)))
    (setf (link-channel other) channel)

    other))

(defun change-association (link association)
  (let ((other (copy-link link)))
    (setf (link-association other) association)

    other))

(defun list-forms (source link data)
  "Frames for another receiver, and forms that nobody may send."
  (let ((usual (logior +has-name+ +hides+)))
    (flet ((refuse (name flags &key (number 1) (sender link))
             (refuse-frame name link (seal-frame sender number flags data))))
      (list (refuse-frame "under another association" (change-association link 2)
                          (seal-frame link 1 usual data))
            (refuse "of another channel" usual
                    :sender (rename-channel link (draw-bytes source 8)))
            (refuse "of another channel, not named" +hides+
                    :sender (rename-channel link (draw-bytes source 8)))
            (refuse "with number 0" usual :number 0)
            (refuse "of a later version" (logior usual #x80))
            (refuse "of a broadcast" (logior +hides+ #x10))
            (refuse "with a name and the end mark" (logior usual +is-end+))
            (refuse "that hides without a change" (logior +has-name+ #x08))
            (refuse "that changes without hiding" (logior +has-name+ #x04))))))

(defun list-cut-frames (link data)
  (loop with whole = (seal-frame link 1 (logior +has-name+ +hides+) data)
        for size in '(0 1 13 20 37 38 45 46 60)
        collect (refuse-frame (format nil "of ~D zeros" size) link (make-octets size))
        collect (refuse-frame (format nil "cut to ~D" size) link (subseq whole 0 size))))

(defun list-wrong-sizes (link data)
  "Frames whose field for a short size holds another number."
  (loop with whole = (seal-frame link 1 (logior +has-name+ +hides+) data)
        for wrong in '(0 1 19 21 47 48 63 255)
        for frame = (copy-seq whole)
        do (setf (aref frame 15) wrong)
        collect (refuse-frame (format nil "with short length ~D" wrong) link frame)))

(defun list-strangers (source)
  (let* ((key (draw-bytes source 16))
         (channel (draw-bytes source 8))
         (addresses (draw-bytes source 12))
         (link (make-link :key key :channel channel :addresses addresses :association 1))
         (data (draw-bytes source 60))
         (short-data (draw-bytes source 20)))
    (append (list-forms source link data)
            (list-cut-frames link data)
            (list-wrong-sizes link short-data))))

(defun list-open-frames (source)
  "Frames with a right code whose flags name a form that nobody may send."
  (loop with key = (draw-bytes source 16)
        with channel = (draw-bytes source 8)
        with addresses = (draw-bytes source 12)
        with link = (make-link :key key :channel channel :association 0)
        with nonce = (join-octets channel (write-big 1 4))
        for (name flags) in '(("the hiding" #x08) ("the changing" #x04))
        for open = (join-octets addresses
                                (vector #x88 #xE5 (logior +has-name+ flags) 0)
                                (write-big 1 4)
                                channel
                                (draw-bytes source 60))
        for frame = (join-octets open (seal-message (name-aes key "GCM") key nonce open #()))
        collect (refuse-frame (format nil "signed under ~A flag alone" name) link frame)))

(defun ask-for-association (name start zeros wanted)
  (make-question (format nil "association of ~A" name)
                 +associate+
                 (list #() #() #() (join-octets start (make-octets zeros)))
                 (octets wanted)))

(defun start-frame (kind form)
  "The first 15 bytes of a frame of a kind, which is a number of 16 bits."
  (join-octets (make-octets 12) (write-big kind 2) (vector form)))

(defun list-associations ()
  (append (loop for flags in (list +has-name+ (logior +has-name+ +hides+) +is-end+ 0)
                append (loop for number below 4
                             for start = (start-frame #x88E5 (logior flags number))
                             for name = (format nil "~D, flags ~D" number flags)
                             collect (ask-for-association name start 23 number)))
          (list (ask-for-association "a frame of 37 bytes" (start-frame #x88E5 1) 22 #xFF)
                (ask-for-association "no bytes" #() 0 #xFF)
                (ask-for-association "type 0x89E5" (start-frame #x89E5 1) 23 #xFF)
                (ask-for-association "type 0x88E4" (start-frame #x88E4 1) 23 #xFF)
                (ask-for-association "type 0x0800" (start-frame #x0800 1) 100 #xFF))))

(defun list-questions ()
  (let ((source (make-chance "network")))
    (append (list-published)
            (list-drawn-sending source)
            (list-refused-sending)
            (list-receiving source)
            (list-strangers source)
            (list-open-frames source)
            (list-associations))))

(defun make-plain-link (key)
  (make-link :key key :channel (make-range 8) :addresses (make-range 12) :association 1))

(defun probe-sending (key data hides)
  (let ((link (make-plain-link key)))
    (ask-to-send "" link hides 5 (make-room (link-addresses link) data) (make-octets 0))))

(defun probe-taking (key data hides)
  (let* ((link (make-plain-link key))
         (flags (if hides (logior +has-name+ +hides+) +has-name+)))
    (ask-to-take "" link 0 (list (seal-frame link 5 flags data)) (make-octets 0))))

(defun make-frame-secret (name way probe size hides)
  (make-secret (format nil "MACsec ~A ~A, key ~D" name way size)
               (lambda (filling)
                 (funcall probe (make-filling size filling) (make-filling 100 filling) hides))))

(defun list-secrets ()
  (loop for size in '(16 32)
        append (loop for (name hides) in '(("sealed" t) ("signed" nil))
                     collect (make-frame-secret name "out" #'probe-sending size hides)
                     collect (make-frame-secret name "in" #'probe-taking size hides))))

(defun list-leftovers (mark)
  (let* ((key (funcall mark 32 1))
         (data (make-octets 60))
         (hidden `(("key" . ,key))))
    (list (make-leftover "MACsec seal" (probe-sending key data t) hidden)
          (make-leftover "MACsec sign" (probe-sending key data nil) hidden)
          (make-leftover "MACsec open" (probe-taking key data t) hidden))))

(defun measure-sending (name hides)
  (let ((link (make-link :key (make-octets 16) :channel (make-octets 8) :association 1)))
    (measure-per-octet name
                       (lambda (size)
                         (ask-to-send "" link hides 5
                                      (make-room (make-octets 12) (make-octets size))
                                      (make-octets 0))))))

(defun list-speeds ()
  (list (measure-sending "MACsec seal, key 16" t)
        (measure-sending "MACsec sign, key 16" nil)))

(add-group (make-group "network"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers
                       :list-speeds #'list-speeds))
