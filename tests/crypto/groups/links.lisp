;;;; MAVLink 2 signing against a small model written from the MAVLink guide.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))

(defpackage :links-group
  (:use :cl :octets :questions :groups :seeded-random :openssl-digests))

(in-package :links-group)

(defconstant +sign+ 1)
(defconstant +accept+ 2)
(defconstant +explain+ 3)

(defconstant +minute+ 6000000
  "The longest delay of a packet, in steps of 10 microseconds.")

(defconstant +most-streams+ 16)
(defconstant +signature-size+ 13)
(defconstant +start+ 1000000000)

(defstruct stream-name
  system component link)

(defparameter *first-stream* (make-stream-name :system 1 :component 1 :link 0))

(defparameter *second-stream* (make-stream-name :system 2 :component 1 :link 0))

(defun draw-packet (source &key (system 1) (component 1) (flags 1) size)
  "A packet of MAVLink 2 before it is signed. Without a size its payload has a drawn one."
  (let* ((payload (draw-bytes source (or size (draw-below source 256))))
         (header (octets #xFD (length payload) flags 0 (draw-below source 256) system component))
         (kind (draw-bytes source 3)))
    (join-octets header kind payload (draw-bytes source 2))))

(defun sign-packet (key packet link time)
  (let ((block (join-octets (octets link) (write-little time 6))))
    (join-octets packet
                 block
                 (subseq (compute-digest "SHA256" (join-octets key packet block)) 0 6))))

(defun ask-to-sign (name key packet time wanted)
  (make-question name +sign+ (list key packet (write-wide time)) wanted))

(defun ask-for-signature (name key packet time)
  (let ((whole (sign-packet key packet 7 time)))
    (ask-to-sign name key packet time (subseq whole (length packet)))))

(defun refuse-to-sign (name packet &optional (time 0))
  (ask-to-sign name (make-octets 32) packet time (encode-text "-")))

(defun replace-octet (octets place value)
  (let ((changed (copy-seq octets)))
    (setf (aref changed place) value)

    changed))

(defun list-drawn-signing (source)
  (loop for index below 120
        for key = (draw-bytes source 32)
        for time = (draw-below source (expt 2 48))
        for packet = (draw-packet source :size (elt '(0 255 nil) (mod index 3)))
        collect (ask-for-signature (format nil "MAVLink sign ~D" index) key packet time)))

(defun list-signing-limits (source)
  (let* ((key (draw-bytes source 32))
         (packet (draw-packet source :size 20))
         (other (draw-packet source))
         (unmarked (draw-packet source :flags 0))
         (whole (draw-packet source :size 9)))
    (list (ask-for-signature "MAVLink sign, last time" key packet (1- (expt 2 48)))
          (refuse-to-sign "MAVLink sign, late" other (expt 2 48))
          (refuse-to-sign "MAVLink sign, no flag" unmarked)
          (refuse-to-sign "MAVLink sign, short" (subseq unmarked 0 11))
          (refuse-to-sign "MAVLink sign, without its checksum"
                          (subseq whole 0 (- (length whole) 2)))
          (refuse-to-sign "MAVLink sign, MAVLink 1" (replace-octet whole 0 #xFE))
          (refuse-to-sign "MAVLink sign, unknown flag" (replace-octet whole 2 3)))))

(defstruct receiver
  "The rules of the guide for signed packets. streams pairs each stream with its last time."
  stored now newest (streams '()))

(defun open-receiver (stored now)
  (make-receiver :stored stored :now now :newest stored))

(defun is-late (receiver time)
  (< (+ time +minute+) (max (receiver-newest receiver) (receiver-now receiver))))

(defun has-room (receiver)
  (< (length (receiver-streams receiver)) +most-streams+))

(defun follows-reset (receiver time)
  (let ((stored (receiver-stored receiver)))
    (or (zerop stored) (> time stored))))

(defun open-stream (receiver stream time)
  "Whether the first packet of a stream is taken."
  (when (and (has-room receiver) (follows-reset receiver time))
    (push (cons stream time) (receiver-streams receiver))

    t))

(defun take-packet (receiver stream time)
  "Whether a packet with a right signature is taken."
  (let ((known (assoc stream (receiver-streams receiver) :test #'equalp)))
    (setf (receiver-newest receiver) (max time (receiver-newest receiver)))

    (cond ((is-late receiver time) nil)
          ((null known) (open-stream receiver stream time))
          ((> time (cdr known)) (setf (cdr known) time) t))))

(defstruct arrival
  "What arrives. stream is nil when the signature is wrong or missing."
  packet stream time)

(defun join-with-sizes (packets)
  (join-list (loop for packet in packets
                   collect (write-big (length packet) 2)
                   collect packet)))

(defun ask-to-accept (name key stored now arrivals)
  (let ((receiver (open-receiver stored now)))
    (make-question (format nil "MAVLink ~A" name) +accept+
                   (list key
                         (join-with-sizes (mapcar #'arrival-packet arrivals))
                         (write-wide stored now))
                   (map 'octets
                        (lambda (arrival)
                          (let ((stream (arrival-stream arrival))
                                (time (arrival-time arrival)))
                            (if (and stream (take-packet receiver stream time)) 1 0)))
                        arrivals))))

(defun draw-stream (source)
  (let* ((system (draw-below source 5))
         (component (draw-below source 5)))
    (make-stream-name :system system :component component :link (draw-below source 2))))

(defun draw-arrival (source key base)
  "One of eight packets is damaged, one is cut and one has no signature."
  (let* ((stream (draw-stream source))
         (time (+ base (draw-range source (* -2 +minute+) (* 2 +minute+))))
         (packet (draw-packet source :size (draw-below source 20)
                                     :system (stream-name-system stream)
                                     :component (stream-name-component stream)))
         (whole (sign-packet key packet (stream-name-link stream) time)))
    (flet ((refuse (wrong)
             (make-arrival :packet wrong :stream nil :time time)))
      (case (draw-below source 8)
        (0 (refuse (draw-damaged source whole)))
        (1 (let ((size (length whole)))
             (refuse (subseq whole 0 (- size (draw-range source 1 size))))))
        (2 (refuse packet))
        (t (make-arrival :packet whole :stream stream :time time))))))

(defun list-drawn-arrivals (source)
  (loop for index below 60
        for key = (draw-bytes source 32)
        for stored = (choose source (list 0 +start+))
        for base = (+ stored 20000000)
        for now = (choose source (list 0 base (+ base +minute+)))
        collect (ask-to-accept (format nil "accept ~D" index) key stored now
                               (loop repeat 60
                                     collect (draw-arrival source key base)))))

(defparameter *key* (make-range 32))

(defun draw-stream-packet (source stream)
  (draw-packet source :size 9
                      :system (stream-name-system stream)
                      :component (stream-name-component stream)))

(defun sign-arrival (source stream time)
  (let ((packet (draw-stream-packet source stream)))
    (make-arrival :packet (sign-packet *key* packet (stream-name-link stream) time)
                  :stream stream
                  :time time)))

(defun sign-arrivals (source stream times)
  (loop for time in times
        collect (sign-arrival source stream time)))

(defun list-late-packets (source)
  "Packets that are a minute late, and one step later than that."
  (loop with time = (+ +start+ (* 60 +minute+))
        for late in (list +minute+ (1+ +minute+))
        for newer = (sign-arrival source *second-stream* time)
        for older = (sign-arrival source *first-stream* (- time late))
        collect (ask-to-accept (format nil "~D behind another stream" late) *key* 0 0
                               (list newer older))
        collect (ask-to-accept (format nil "~D behind the clock" late) *key* 0 time
                               (sign-arrivals source *first-stream* (list (- time late))))))

(defun list-repeated-times (source)
  (loop for (name . times) in `(("played again after a newer one"
                                 ,@(loop for step in '(0 10 5 10 9 11 11)
                                         collect (+ +start+ step)))
                                ("times of six bytes"
                                 #x01FFFFFFFFFF #x020000000000 #x020000000000
                                 #x02FFFFFFFFFF #x030000000000)
                                ("time 0" 0 0))
        collect (ask-to-accept name *key* 0 0 (sign-arrivals source *first-stream* times))))

(defun list-held-packets (source first)
  "A packet that somebody held back for an hour, and packets from around a reset."
  (let* ((later (sign-arrival source *second-stream* (+ +start+ (* 60 +minute+))))
         (held (sign-arrival source *first-stream* (1+ +start+)))
         (around (sign-arrivals source *first-stream* (list +start+ (1+ +start+)))))
    (list (ask-to-accept "held back for an hour" *key* 0 0 (list first later held))
          (ask-to-accept "from before a reset" *key* +start+ 0 around))))

(defun list-wrong-headers (source)
  "Packets with a right signature over a wrong header."
  (loop for (place value) in '((0 #xFE) (1 8) (1 10) (2 0) (2 3))
        for packet = (replace-octet (draw-stream-packet source *first-stream*) place value)
        for whole = (sign-packet *key* packet (stream-name-link *first-stream*) +start+)
        collect (ask-to-accept (format nil "byte ~D is ~D" place value) *key* 0 0
                               (list (make-arrival :packet whole :stream nil :time +start+)))))

(defun list-limits (source)
  (let* ((first (sign-arrival source *first-stream* +start+))
         (again (sign-arrival source *first-stream* +start+))
         (late-packets (list-late-packets source))
         (repeated-times (list-repeated-times source))
         (held-packets (list-held-packets source first)))
    (append (list (ask-to-accept "same time twice" *key* 0 0 (list first again)))
            late-packets
            repeated-times
            held-packets
            (list-wrong-headers source))))

(defconstant +accepted+ 0)
(defconstant +not-signed+ 1)
(defconstant +wrong-code+ 2)
(defconstant +too-late+ 3)
(defconstant +repeated+ 4)
(defconstant +older-than-reset+ 5)
(defconstant +no-room+ 6)

(defun list-first-reasons (key packets)
  "Packets with the answer to each, while the receiver has room."
  (let* ((good (sign-packet key (elt packets 1) 0 (+ +start+ 10)))
         (end (1- (length good))))
    `((,good ,+accepted+)
      (,good ,+repeated+)
      (,(sign-packet key (elt packets 1) 0 (+ +start+ 5)) ,+repeated+)
      (,(elt packets 1) ,+not-signed+)
      (,(make-octets 0) ,+not-signed+)
      (,(subseq good 0 end) ,+not-signed+)
      (,(flip-bit good (* 8 end)) ,+wrong-code+)
      (,(sign-packet (make-octets 32) (elt packets 2) 0 (+ +start+ 20)) ,+wrong-code+)
      (,(sign-packet key (elt packets 3) 0 (1- +start+)) ,+older-than-reset+)
      (,(sign-packet key (elt packets 1) 1 (+ +start+ 11)) ,+accepted+))))

(defun list-last-reasons (key packets newest)
  "Packets that fill the receiver, and those after them."
  (append
   (loop for system from 2 below +most-streams+
         collect (list (sign-packet key (elt packets system) 0 (+ +start+ 20)) +accepted+))
   `((,(sign-packet key (elt packets 16) 0 (+ +start+ 20)) ,+no-room+)
     (,(sign-packet key (elt packets 1) 0 newest) ,+accepted+)
     (,(sign-packet key (elt packets 2) 0 (+ +start+ 21)) ,+too-late+))))

(defun ask-for-reasons (source)
  "One packet for each reason to refuse, and the newest time at the end."
  (let* ((key (draw-bytes source 32))
         (packets (loop for system below 20
                        collect (draw-packet source :system system :size 9)))
         (newest (+ +start+ (* 2 +minute+)))
         (sent (append (list-first-reasons key packets)
                       (list-last-reasons key packets newest))))
    (make-question "MAVLink reasons" +explain+
                   (list key (join-with-sizes (mapcar #'first sent)) (write-wide +start+ 0))
                   (join-octets (mapcar #'second sent) (write-wide newest)))))

(defun list-questions ()
  (let* ((source (make-chance 2))
         (drawn-signing (list-drawn-signing source))
         (signing-limits (list-signing-limits source))
         (drawn-arrivals (list-drawn-arrivals source))
         (limits (list-limits source)))
    (append drawn-signing signing-limits drawn-arrivals limits
            (list (ask-for-reasons source)))))

(defun probe-signing (key)
  (make-probe +sign+ key (draw-packet (make-chance 3) :size 40) (make-octets 8)))

(defun list-secrets ()
  (list (make-secret "MAVLink sign"
                     (lambda (filling) (probe-signing (make-filling 32 filling))))))

(defun list-leftovers (mark)
  (let ((key (funcall mark 32 5)))
    (list (make-leftover "MAVLink sign" (probe-signing key) `(("key" . ,key))))))

(add-group (make-group "links"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers))
