;;;; The 16 DMA channels of the RP2350. A channel moves an item whenever the device it is tied to
;;;; asks.

(defpackage :dma-channels
  (:use :cl :words :core-state :chip-state :chip-parts)
  (:export #:move-items #:is-tied-to #:is-listened-to #:count-request #:attach-channels))

(in-package :dma-channels)

(defconstant +channel-count+ 16)
(defconstant +always+ 63 "The request that always asks.")
(defconstant +busy+ #x04000000)
(defconstant +first-status+ #x40C)
(defconstant +end-of-status+ #x440)
(defconstant +first-counter+ #x800)
(defconstant +end-of-counters+ #xC00)
(defconstant +most-requests+ 63)

(defstruct (dma-channel (:conc-name channel-))
  "Requests counts those that came and moved nothing yet."
  (number 0 :type (mod 16))
  (source 0 :type word)
  (target 0 :type word)
  (count 0 :type word)
  (reload 0 :type word)
  (control 0 :type word)
  (requests 0 :type (mod 64))
  (is-busy nil :type boolean))

(defun make-channel-list ()
  (loop for number from 0 below +channel-count+
        collect (make-dma-channel :number number)))

(defstruct channels
  "Done has a bit for each channel that has moved all its items."
  (items (make-channel-list) :type list)
  (done 0 :type word)
  (is-moving nil :type boolean))

(defun is-on (channel)
  (logbitp 0 (channel-control channel)))

(defun find-width (channel)
  (ash 1 (ldb (byte 2 2) (channel-control channel))))

(defun find-request (channel)
  (ldb (byte 6 17) (channel-control channel)))

(defun is-tied-to (chip request)
  "Whether a channel that runs waits for a request."
  (some (lambda (channel)
          (and (channel-is-busy channel) (= (find-request channel) request)))
        (channels-items (chip-channels chip))))

(defun is-listened-to (chip request)
  "Whether a channel names a request, also one that does not run."
  (find request (channels-items (chip-channels chip)) :key #'find-request))

(defun count-request (chip request)
  "Each channel that listens counts the request, whether it runs or not."
  (dolist (channel (channels-items (chip-channels chip)))
    (when (= (find-request channel) request)
      (setf (channel-requests channel)
            (min (1+ (channel-requests channel)) +most-requests+)))))

;;; One item

(defun check-reach (channel address)
  (when (>= address +shared+)
    (stop-run "DMA channel ~D can't reach ~A" (channel-number channel) (write-hex address))))

(defun store-item (core target width value)
  "A device gets a byte on each of the four byte lanes."
  (if (<= #x40000000 target #x5FFFFFFF)
      (write-memory core (logandc2 target 3) 4 (if (= width 1) (* value #x01010101) value))
      (write-memory core target width value)))

(defun copy-item (core channel width)
  (handler-case (store-item core
                            (channel-target channel)
                            width
                            (read-memory core (channel-source channel) width))
    (core-fault (fault)
      (stop-run "DMA channel ~D: ~A" (channel-number channel) (fault-text fault)))))

(defun move-address (address width ring)
  "The next address, which stays inside a ring of so many bits when there is one."
  (let ((next (to-word (+ address width))))
    (if (zerop ring)
        next
        (dpb next (byte ring 0) address))))

(defun move-addresses (channel width)
  (let* ((control (channel-control channel))
         (ring (ldb (byte 4 8) control))
         (is-target-ring (logbitp 12 control)))
    (when (logbitp 4 control)
      (setf (channel-source channel)
            (move-address (channel-source channel) width (if is-target-ring 0 ring))))

    (when (logbitp 6 control)
      (setf (channel-target channel)
            (move-address (channel-target channel) width (if is-target-ring ring 0))))))

(defun start-follower (chip channels channel)
  "A channel that is on starts when the one ends that names it. A channel that names itself has no
follower."
  (let* ((next (ldb (byte 4 13) (channel-control channel)))
         (follower (nth next (channels-items channels))))
    (when (and (/= next (channel-number channel)) (is-on follower))
      (begin-channel chip follower))))

(defun is-quiet (channel)
  (logbitp 23 (channel-control channel)))

(defun end-round (chip channels channel)
  "A channel without an end takes its count again."
  (unless (is-quiet channel)
    (setf (ldb (byte 1 (channel-number channel)) (channels-done channels)) 1))

  (cond ((= (ash (channel-reload channel) -28) 1)
         (setf (channel-count channel) (ldb (byte 28 0) (channel-reload channel))))
        (t
         (setf (channel-is-busy channel) nil)
         (start-follower chip channels channel))))

(defun move-item (chip channels channel)
  (let ((width (find-width channel)))
    (check-reach channel (channel-source channel))
    (check-reach channel (channel-target channel))
    (copy-item (chip-core chip) channel width)
    (move-addresses channel width)

    (when (zerop (decf (channel-count channel)))
      (end-round chip channels channel))))

;;; All that can move

(defun is-running (channel)
  (and (channel-is-busy channel) (is-on channel)))

(defun is-asked (channel requests)
  (or (plusp (channel-requests channel))
      (logbitp (find-request channel) requests)))

(defun move-round (chip channels)
  "Moves an item in each channel whose device asked at the start. Gives whether one moved."
  (let ((requests (logior (ash 1 +always+) (gather-requests chip)))
        (has-moved nil))
    (dolist (channel (channels-items channels) has-moved)
      (when (and (is-running channel) (is-asked channel requests))
        (setf (channel-requests channel) (max (1- (channel-requests channel)) 0))
        (move-item chip channels channel)
        (setf has-moved t)))))

(defun move-items (chip)
  "Moves every item that can move at the present time."
  (let ((channels (chip-channels chip)))
    (unless (channels-is-moving channels)
      (setf (channels-is-moving channels) t)

      (loop repeat 100000
            while (and (some #'is-running (channels-items channels))
                       (move-round chip channels)))

      (setf (channels-is-moving channels) nil))))

;;; Registers

(defun refuse-second-names (offset)
  (stop-run "the second names of DMA registers at ~A are not in the simulator" (write-hex offset)))

(defun find-channel (channels offset)
  (nth (floor offset #x40) (channels-items channels)))

(defun read-channel (channel offset)
  (case (mod offset #x40)
    (0 (channel-source channel))
    (4 (channel-target channel))
    (8 (logior (channel-count channel) (logand (channel-reload channel) #xF0000000)))
    ((12 16) (logior (channel-control channel) (if (channel-is-busy channel) +busy+ 0)))
    (t (refuse-second-names offset))))

(defun is-status-offset (offset)
  (and (<= +first-status+ offset (1- +end-of-status+))
       (= (mod offset 16) 12)))

(defun is-counter-offset (offset)
  "A write there clears the count of requests of a channel."
  (and (<= +first-counter+ offset (1- +end-of-counters+))
       (zerop (mod offset #x40))))

(defun read-channels (chip channels offset)
  (cond ((< offset #x400) (read-channel (find-channel channels offset) offset))
        ((= offset #x400) (channels-done channels))
        ((is-status-offset offset) (logand (channels-done channels) (held chip :dma (- offset 8))))
        ((= offset #x464) 0)))

(defun begin-channel (chip channel)
  (let ((number (channel-number channel))
        (count (ldb (byte 28 0) (channel-reload channel)))
        (width (find-width channel)))
    (unless (and (zerop (mod (channel-source channel) width))
                 (zerop (mod (channel-target channel) width)))
      (stop-run "DMA channel ~D has an address that is no multiple of ~D" number width))

    (when (zerop count)
      (stop-run "DMA channel ~D starts with nothing to move" number))

    (setf (channel-count channel) count)
    (setf (channel-is-busy channel) t)
    (ask-for-time chip (read-seconds chip))))

(defun change-control (channel value kind)
  "Gives the new word of the control register."
  (let* ((old (channel-control channel))
         (new (ecase kind
                (0 value)
                (1 (logxor old value))
                (2 (logior old value))
                (3 (logandc2 old value)))))
    (setf (channel-control channel) (ldb (byte 26 0) new))))

(defun control-channel (chip channel value kind)
  (let ((new (change-control channel value kind)))
    (when (and (logbitp 0 new) (zerop kind))
      (begin-channel chip channel))))

(defun write-channel (chip channel store)
  (let ((place (mod (stored-offset store) #x40))
        (value (stored-value store))
        (kind (stored-kind store)))
    (when (and (plusp kind) (not (member place '(12 16))))
      (stop-run "a bit of a DMA address is changed"))

    (when (and (channel-is-busy channel) (not (member place '(12 16))))
      (stop-run "DMA channel ~D is changed while it runs" (channel-number channel)))

    (case place
      (0 (setf (channel-source channel) value))
      (4 (setf (channel-target channel) value))
      (8 (setf (channel-reload channel) value)
       (setf (channel-count channel) (ldb (byte 28 0) value)))
      (12 (control-channel chip channel value kind))
      (16 (change-control channel value kind))
      (28 (setf (channel-reload channel) value)
       (begin-channel chip channel))
      (t (refuse-second-names (stored-offset store))))))

(defun abort-channels (channels value)
  (dolist (channel (channels-items channels))
    (when (logbitp (channel-number channel) value)
      (when (is-on channel)
        (stop-run "DMA channel ~D is aborted while it is on (erratum E5)"
                  (channel-number channel)))

      (setf (channel-is-busy channel) nil))))

(defun write-channels (chip channels store)
  (let ((offset (stored-offset store))
        (value (stored-value store)))
    (cond ((< offset #x400)
           (write-channel chip (find-channel channels offset) store)
           (move-items chip)
           t)
          ((or (= offset #x400) (is-status-offset offset))
           (setf (channels-done channels) (logandc2 (channels-done channels) value))
           t)
          ((= offset #x464)
           (abort-channels channels value)
           t)
          ((is-counter-offset offset)
           (setf (channel-requests (find-channel channels (- offset +first-counter+))) 0)
           t))))

(defun read-lines (chip channels)
  "The four interrupt lines, each for the channels that its own register names."
  (loop for line from 0 below 4
        for enabled = (held chip :dma (+ #x404 (* line 16)))
        when (logtest (channels-done channels) enabled)
          sum (ash 1 (+ 10 line))))

(defun attach-channels (chip)
  (setf (chip-channels chip) (make-channels))
  (add-part chip
            (make-part :key :dma
                       :reset (lambda () (setf (chip-channels chip) (make-channels)))
                       :read (lambda (offset) (read-channels chip (chip-channels chip) offset))
                       :write (lambda (store) (write-channels chip (chip-channels chip) store))
                       :read-lines (lambda () (read-lines chip (chip-channels chip))))))
