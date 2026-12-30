;;;; A computer that uses the network card of a board and reads its log at the same time.

(defpackage :network-host
  (:use :cl :words :octets :core-state :chip-state :stories :usb-controller :usb-host
        :network-blocks)
  (:export #:user #:make-user #:outage #:make-outage #:outage-pull-at #:outage-back-at
           #:connect-network-host))

(in-package :network-host)

(defconstant +log+ 2)
(defconstant +notices+ 3)
(defconstant +data+ 4)
(defconstant +outward+ 5 "Stands for endpoint 4 in the other direction.")
(defconstant +speed+ 12000000)
(defconstant +packet-time+ 52d-6)
(defconstant +look-pause+ 125d-6)

(defstruct user
  "Who the frames are for. Begin is called when the cable is in. Take-frames gives the frames of the
next block, and give-frame gets each frame that came. Choose-pause gets the seconds until the next
look at the card and gives those to wait."
  (begin (constantly nil) :type function)
  (take-frames (constantly '()) :type function)
  (give-frame #'identity :type function)
  (choose-pause #'identity :type function))

(defstruct outage
  "When the cable is pulled and when it is put in again, or NIL."
  (pull-at nil :type moment)
  (back-at nil :type moment))

(defstruct link
  "The card in use. Odd says for each way whether its next packet is an odd one. Arriving holds a
block that has not ended, and leaving the packets of one that the board has not taken yet."
  (host nil :type host)
  (user nil :type user)
  (outage nil :type outage)
  (stream nil :type stream)
  (odd (make-array 6 :initial-element nil) :type simple-vector)
  (is-in nil :type boolean)
  (arriving (make-output) :type vector)
  (leaving '() :type list)
  (block-number 0 :type fixnum))

(defun find-chip (link)
  (host-chip (link-host link)))

(defun read-link-time (link)
  (read-host-time (link-host link)))

(defun tell (link control &rest arguments)
  (format (link-stream link) "~?~%" control arguments)
  (finish-output (link-stream link)))

(defun turn-odd (link way)
  (setf (svref (link-odd link) way) (not (svref (link-odd link) way))))

;;; Requests

(defun demand (link request next)
  "Makes a request that the board has to carry out."
  (in-turn
    (:then answer (ask (link-host link) request))
    (unless answer
      (stop-run "the board refuses ~A" (request-name request)))
    (funcall next answer)))

(defun switch-data (link value next)
  "Turns the data interface on or off, after which its packets begin with an even one."
  (dolist (way (list +notices+ +data+ +outward+))
    (setf (svref (link-odd link) way) nil))

  (setf (link-is-in link) nil)

  (in-turn
    (:then nil (demand link (make-request :name (format nil "the data interface at ~D" value)
                                          :kind #x01 :number 11 :value value :index 3)))
    (:then held (demand link (make-request :name "the interface that is on"
                                           :kind #x81 :number 10 :index 3 :size 1)))
    (unless (equalp held (vector value))
      (stop-run "the board forgot whether its data interface is on"))
    (funcall next nil)))

(defun check-limits (limits)
  "The limits are those of a structure of 28 bytes with 16 bit blocks."
  (unless (= (length limits) 28)
    (stop-run "the limits of the blocks have ~D bytes" (length limits)))

  (flet ((field (place)
           (read-little limits place 2)))
    (unless (and (= (field 0) 28)
                 (= (field 2) 1)
                 (>= (min (read-little limits 4 4) (read-little limits 16 4)) +largest-block+))
      (stop-run "the limits of the blocks are ~A" (coerce limits 'list)))

    (unless (and (= (field 8) 4)
                 (= (field 10) 0)
                 (= (field 20) 4)
                 (= (field 22) 0))
      (stop-run "packets don't begin at a word"))))

(defun encode-block-size ()
  (let ((data (make-octets 4)))
    (write-little data 0 4 +largest-block+)
    data))

(defun agree-on-limits (link next)
  (in-turn
    (:then limits (demand link (make-request :name "the limits" :kind #xA1 :number #x80 :index 2
                                             :size 28)))
    (check-limits limits)
    (:then size (demand link (make-request :name "the size of a block" :kind #xA1 :number #x85
                                           :index 2 :size 4)))
    (unless (equalp size (encode-block-size))
      (stop-run "the board gives a wrong size of its blocks"))
    (:then nil (demand link (make-request :name "a size of a block" :kind #x21 :number #x86
                                          :index 2 :size 4 :data (encode-block-size))))
    (:then agreed (ask (link-host link) (make-request :name "long tables" :kind #x21 :number #x84
                                                      :value 1 :index 2)))
    (when agreed
      (stop-run "the board agrees to tables that it can't read"))
    (funcall next nil)))

(defun bind-card (link next)
  "Makes the requests of cdc_ncm_bind_common in its order, and some of other systems."
  (in-turn
    (:then nil (switch-data link 1))
    (:then nil (switch-data link 0))
    (:then nil (agree-on-limits link))
    (:then nil (pause (link-host link) 0.01d0))
    (:then nil (switch-data link 1))
    (:then nil (demand link (make-request :name "the filter" :kind #x21 :number #x43 :value #x0E
                                          :index 2)))
    (funcall next nil)))

;;; Packets from the board

(defun take-from (link endpoint)
  (let ((packet (take-packet (find-chip link) endpoint (svref (link-odd link) endpoint))))
    (when (eq packet :refused)
      (stop-run "the board refuses to send on endpoint ~D" endpoint))

    (when packet
      (turn-odd link endpoint))

    packet))

(defun print-log (link)
  (let ((packet (take-from link +log+)))
    (when packet
      (write-string (decode-text packet) (link-stream link))
      (finish-output (link-stream link)))))

(defun make-notice (kind value size)
  (let ((data (make-octets (+ 8 size))))
    (setf (aref data 0) #xA1)
    (setf (aref data 1) kind)
    (write-little data 2 2 value)
    (write-little data 4 2 2)
    (write-little data 6 2 size)
    data))

(defun make-speed-notice ()
  (let ((data (make-notice #x2A 0 8)))
    (write-little data 8 4 +speed+)
    (write-little data 12 4 +speed+)
    data))

(defparameter *speed-notice* (make-speed-notice))
(defparameter *cable-notice* (make-notice 0 1 0))

(defun take-notice (link)
  (let ((notice (take-from link +notices+)))
    (unless (or (null notice) (equalp notice *speed-notice*))
      (unless (equalp notice *cable-notice*)
        (stop-run "the board sends a wrong notice: ~A" (coerce notice 'list)))

      (setf (link-is-in link) t)
      (funcall (user-begin (link-user link)))
      (tell link "the cable is in at ~A" (write-fixed (read-link-time link) 3)))))

(defun end-arriving-block (link)
  (let ((frames (unpack-frames (coerce (link-arriving link) 'octets))))
    (setf (fill-pointer (link-arriving link)) 0)

    (dolist (frame frames)
      (funcall (user-give-frame (link-user link)) frame))))

(defun take-data (link)
  "Takes one packet of a block, and gives how many there were."
  (let ((packet (take-from link +data+))
        (arriving (link-arriving link)))
    (cond ((null packet) 0)
          (t
           (append-octets arriving packet)

           (when (or (< (length packet) +packet-size+)
                     (= (length arriving) +largest-block+))
             (end-arriving-block link))

           1))))

;;; Packets for the board

(defun split-block (data)
  (loop for place from 0 below (length data) by +packet-size+
        collect (subseq data place (min (length data) (+ place +packet-size+)))))

(defun fill-block (link)
  (let ((frames (funcall (user-take-frames (link-user link)))))
    (when frames
      (incf (link-block-number link))
      (setf (link-leaving link) (split-block (pack-frames frames (link-block-number link)))))))

(defun send-data (link)
  "Sends one packet of a block, and gives how many the board took."
  (when (and (link-is-in link) (null (link-leaving link)))
    (fill-block link))

  (let ((packet (first (link-leaving link)))
        (is-odd (svref (link-odd link) +outward+)))
    (cond ((and packet (eq (give-packet (find-chip link) +data+ is-odd packet) :taken))
           (turn-odd link +outward+)
           (pop (link-leaving link))
           1)
          (t 0))))

;;; The card in use

(defun is-pulled (link)
  (let ((pull-at (outage-pull-at (link-outage link))))
    (and pull-at
         (>= (read-link-time link) pull-at))))

(defun move-packets (link)
  "Gives how many packets of data went over the cable."
  (print-log link)
  (take-notice link)
  (+ (take-data link) (send-data link)))

(defun exchange-frames (link next)
  "Goes on once the cable is pulled."
  (if (is-pulled link)
      (funcall next nil)
      (let* ((moved (move-packets link))
             (seconds (if (zerop moved) +look-pause+ (* +packet-time+ moved))))
        (pause (link-host link)
               (funcall (user-choose-pause (link-user link)) seconds)
               (lambda (time)
                 (declare (ignore time))
                 (exchange-frames link next))))))

(defun wait-for-cable (link next)
  (let ((outage (link-outage link))
        (now (read-link-time link)))
    (tell link "the cable is out at ~A" (write-fixed now 3))
    (setf (link-is-in link) nil)
    (setf (outage-pull-at outage) nil)

    (unless (outage-back-at outage)
      (stop-run "the cable stays out"))

    (pause (link-host link) (- (outage-back-at outage) now) next)))

(defun forget-packets (link)
  (setf (svref (link-odd link) +log+) nil)
  (setf (fill-pointer (link-arriving link)) 0)
  (setf (link-leaving link) '()))

(defun use-card (link)
  (forget-packets link)

  (in-turn
    (:then nil (open-port (link-host link)))
    (:then nil (bind-card link))
    (:then nil (exchange-frames link))
    (:then nil (wait-for-cable link))
    (tell-story (link-host link))))

(defun connect-network-host (chip user outage stream)
  "Puts a computer at the other end of the cable, which tells on the stream how it goes. Gives the
host."
  (let* ((host (make-host :chip chip))
         (link (make-link :host host :user user :outage outage :stream stream)))
    (setf (host-use-port host) (lambda (host)
                                 (declare (ignore host))
                                 (use-card link)))
    (connect-host chip host)
    host))
