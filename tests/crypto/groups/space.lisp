;;;; CCSDS 355.0-B-2 frames against a model that uses OpenSSL's AES.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../models/openssl_codes.lisp" *load-truename*))

(defpackage :space-group
  (:use :cl :octets :questions :groups :seeded-random :openssl-ciphers :openssl-codes))

(in-package :space-group)

(defconstant +sign-command+ 1)
(defconstant +seal-telemetry+ 2)
(defconstant +check-command+ 3)
(defconstant +open-telemetry+ 4)
(defconstant +tell-growth+ 5)

(defconstant +telemetry+ 2
  "The kind of frame that is sealed. Kinds 0 and 1 are commands, which are signed.")

(defconstant +tag-size+ 16)

(defparameter *index* #(#x12 #x34))

(defparameter *name* #(1 2 3 4))

(defparameter *no-mask* (make-octets 12))

(defparameter *header-masks*
  (vector #(0 0 #xFC 0 0) #(0 0 #xFC 0 0 #xFF) #(0 #x0E 0 0 0 0))
  "The bits of the header that a tag covers for each kind of frame.")

(defparameter *command-numbers*
  (list 0 50 (- (expt 2 16) 6) (- (expt 2 24) 6) (expt 2 31)))

(defparameter *telemetry-numbers*
  (append *command-numbers* (list (- (expt 2 32) 6) (- (expt 2 48) 6) (expt 2 60))))

(defstruct link
  "One key, and the bits that a tag covers beside those of the standard."
  kind key (more *no-mask*))

(defstruct (sent-frame (:conc-name frame-))
  head data number (index *index*) (name *name*))

(defun is-telemetry (link)
  (= (link-kind link) +telemetry+))

(defun find-header-mask (link)
  (map 'octets #'logior (elt *header-masks* (link-kind link)) (link-more link)))

(defun find-header-size (kind)
  (length (elt *header-masks* kind)))

(defun mask-header (link head)
  (map 'octets #'logand head (find-header-mask link)))

(defun sign-command (link frame)
  (let ((head (frame-head frame))
        (body (join-octets (frame-index frame) (write-big (frame-number frame) 4)
                           (frame-data frame))))
    (join-octets head body
                 (compute-cmac (link-key link) (join-octets (mask-header link head) body)))))

(defun seal-telemetry (link frame)
  (let* ((head (frame-head frame))
         (index (frame-index frame))
         (nonce (join-octets (frame-name frame) (write-wide (frame-number frame))))
         (extra (join-octets (mask-header link head) index (make-octets 12))))
    (join-octets head index nonce
                 (seal-message "AES-256-GCM" (link-key link) nonce extra (frame-data frame)))))

(defun protect-frame (link frame)
  (if (is-telemetry link)
      (seal-telemetry link frame)
      (sign-command link frame)))

(defun choose-size (source)
  (choose source '(13 14 15 16 17 40 200 1000)))

(defun draw-frame (source kind size-maker)
  "size-maker gives the size of the data once the header is drawn."
  (let ((head (draw-bytes source (find-header-size kind))))
    (make-sent-frame :head head :data (draw-bytes source (funcall size-maker)) :number 1)))

(defun draw-sized-frame (source kind size)
  (draw-frame source kind (lambda () size)))

(defun draw-more (source)
  "No further bits, or drawn ones."
  (let ((drawn (draw-bytes source 12)))
    (choose source (list *no-mask* drawn))))

(defun mark-form (link)
  (join-octets (vector (link-kind link)) (link-more link)))

(defun make-room (frame kind)
  "A frame before it is sent, with room for what the sender adds."
  (join-octets (frame-head frame)
               (make-octets (if (= kind +telemetry+) 14 6))
               (frame-data frame)
               (make-octets +tag-size+)))

(defun ask-to-send (name link numbers room wanted)
  "numbers holds the stored number, and a second one for a sender that skips its preparation."
  (make-question name (if (is-telemetry link) +seal-telemetry+ +sign-command+)
                 (list (link-key link) (mark-form link) (apply #'write-wide numbers) room)
                 wanted))

(defun mark-sent (frame)
  (join-octets #(1) frame))

(defun mark-refused (frame)
  (join-octets #(0) frame))

(defun list-drawn-sending (source)
  (loop for index below 90
        for kind = (mod index 3)
        for key = (draw-bytes source 32)
        for link = (make-link :kind kind :key key :more (draw-more source))
        for frame = (draw-frame source kind (lambda () (choose-size source)))
        for stored = (choose source (list 0 1 1000 (- (expt 2 32) 2) (1- (expt 2 32))))
        do (setf (frame-number frame) (max stored 1))
        collect (ask-to-send (format nil "frame out ~D" index) link (list stored)
                             (make-room frame kind)
                             (mark-sent (protect-frame link frame)))))

(defun refuse-to-send (name kind numbers size)
  (let ((room (make-octets size)))
    (ask-to-send name (make-link :kind kind :key (make-octets 32)) numbers room
                 (mark-refused room))))

(defun list-refused-sending ()
  (list (refuse-to-send "frame too short 1" 1 '(0) 33)
        (refuse-to-send "frame too short 2" 2 '(0) 41)
        (refuse-to-send "command numbers run out" 1 (list (expt 2 32)) 60)
        (refuse-to-send "frame out before prepare 1" 1 '(0 1) 60)
        (refuse-to-send "frame out before prepare 2" 2 '(0 1) 60)))

(defun list-shortest-sending (source)
  (loop for (kind size) in '((0 7) (1 6) (2 6))
        for link = (make-link :kind kind :key (draw-bytes source 32))
        for frame = (draw-sized-frame source kind size)
        collect (ask-to-send (format nil "shortest frame out ~D" kind) link '(0)
                             (make-room frame kind)
                             (mark-sent (protect-frame link frame)))))

(defun mark-opened (whole data)
  "What a sealed frame holds after it was opened in its place."
  (join-octets (subseq whole 0 20) data (subseq whole (- (length whole) +tag-size+))))

(defun ask-to-take (name link numbers frames wanted)
  "numbers holds the last number that was taken and the widest step to the next."
  (let ((sent (loop for frame in frames
                    collect (write-big (length frame) 2)
                    collect frame)))
    (make-question name (if (is-telemetry link) +open-telemetry+ +check-command+)
                   (list (link-key link) (mark-form link) (apply #'write-wide numbers)
                         (join-list sent))
                   wanted)))

(defun damage-received (source link whole)
  "Gives a frame with one bit changed, and whether the tag leaves that bit free."
  (let* ((place (draw-below source (length whole)))
         (shift (draw-below source 8))
         (mask (find-header-mask link)))
    (values (flip-bit whole (+ (* 8 place) shift))
            (and (< place (length mask))
                 (not (logbitp shift (aref mask place)))))))

(defun judge-received (source link frame is-next)
  "The bytes that arrive, whether they are taken, and what the receiver holds after them."
  (let ((whole (protect-frame link frame))
        (is-good is-next))
    (when (zerop (draw-below source 4))
      (multiple-value-bind (damaged is-free) (damage-received source link whole)
        (setf whole damaged)
        (setf is-good (and is-good is-free))))

    (values whole
            is-good
            (if (and is-good (is-telemetry link))
                (mark-opened whole (frame-data frame))
                whole))))

(defun ask-for-many-frames (source index)
  (let* ((kind (mod index 3))
         (key (draw-bytes source 32))
         (link (make-link :kind kind :key key :more (draw-more source)))
         (start (choose source (if (is-telemetry link) *telemetry-numbers* *command-numbers*)))
         (step (choose source '(1 8 1000)))
         (last start)
         (arrived '())
         (answers '()))
    (loop repeat 12
          for frame = (draw-sized-frame source kind (draw-range source 16 40))
          for number = (max 0 (+ last (draw-range source -2 12)))
          for is-next = (and (< last number) (<= number (+ last step)))
          do (setf (frame-number frame) number)
             (multiple-value-bind (whole is-good held) (judge-received source link frame is-next)
               (push whole arrived)
               (push (join-octets (vector (if is-good 1 0)) held) answers)

               (when is-good
                 (setf last number))))

    (ask-to-take (format nil "frames in ~D" index) link (list start step) (reverse arrived)
                 (join-list (reverse answers)))))

(defun list-receiving (source)
  (loop for index below 60
        collect (ask-for-many-frames source index)))

(defun refuse-frame (name link whole)
  (ask-to-take name link '(0 8) (list whole) (mark-refused whole)))

(defun list-other-receivers (source link)
  "Frames under the right key that name another index or another sender."
  (let ((kind (link-kind link)))
    (append
     (loop for index in '(#(#x12 #x35) #(#x13 #x34) #(#x34 #x12))
           for frame = (draw-sized-frame source kind 20)
           do (setf (frame-index frame) index)
           collect (refuse-frame (format nil "frame ~D for ~A" kind (print-hex index)) link
                                 (protect-frame link frame)))
     (when (is-telemetry link)
       (loop for place below 4
             for name = (copy-seq *name*)
             for frame = (draw-sized-frame source kind 20)
             do (setf (aref name place) #x55)
                (setf (frame-name frame) name)
             collect (refuse-frame (format nil "frame of sender ~A" (print-hex name)) link
                                   (protect-frame link frame)))))))

(defun list-sizes (source link shortest)
  "Frames that are too short, the shortest good one and two long ones."
  (let* ((kind (link-kind link))
         (added (if (is-telemetry link) 30 22))
         (room (- shortest (find-header-size kind) added)))
    (append
     (loop for size in (list 0 1 12 (1- shortest))
           collect (refuse-frame (format nil "frame ~D of ~D" kind size) link (make-octets size)))
     (loop for size in (list room 250 1000)
           for frame = (draw-sized-frame source kind size)
           for whole = (protect-frame link frame)
           for held = (if (is-telemetry link) (mark-opened whole (frame-data frame)) whole)
           collect (ask-to-take (format nil "frame ~D with ~D bytes" kind size) link '(0 8)
                                (list whole) (join-octets #(1) held))))))

(defun list-strangers (source)
  (loop for (kind shortest) in '((0 34) (1 34) (2 42))
        for link = (make-link :kind kind :key (draw-bytes source 32))
        append (list-other-receivers source link)
        append (list-sizes source link shortest)))

(defun find-growth (kind)
  (let ((frame (make-sent-frame :head (make-octets (find-header-size kind))
                                :data (make-octets 20)
                                :number 1))
        (link (make-link :kind kind :key (make-octets 32))))
    (- (length (protect-frame link frame)) (find-header-size kind) 20)))

(defun list-growth ()
  (list (make-question "how much frames grow" +tell-growth+ '()
                       (octets (find-growth 0) (find-growth +telemetry+)))))

(defun list-questions ()
  (let ((source (make-chance 8)))
    (append (list-drawn-sending source)
            (list-refused-sending)
            (list-shortest-sending source)
            (list-receiving source)
            (list-strangers source)
            (list-growth))))

(defun probe-command (key data)
  (make-probe +sign-command+ key #(1) (write-wide 5)
              (join-octets (make-octets 12) data (make-octets +tag-size+))))

(defun probe-telemetry (key data)
  (make-probe +seal-telemetry+ key #(2) (write-wide 5)
              (join-octets (make-octets 20) data (make-octets +tag-size+))))

(defun list-secrets ()
  (list (make-secret "SDLS command sign"
                     (lambda (filling) (probe-command (make-filling 32 filling) (make-range 20))))
        (make-secret "SDLS telemetry seal"
                     (lambda (filling)
                       (probe-telemetry (make-filling 32 filling) (make-filling 20 filling))))))

(defun list-leftovers (mark)
  (let* ((key (funcall mark 32 7))
         (hidden `(("key" . ,key))))
    (list (make-leftover "SDLS command sign" (probe-command key (make-range 20)) hidden)
          (make-leftover "SDLS telemetry seal" (probe-telemetry key (make-range 20)) hidden))))

(add-group (make-group "space"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers))
