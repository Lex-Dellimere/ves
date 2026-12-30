;;;; The USB bus as the controller of the RP2040 sees it: the rest that the revisions B0 and B1 want
;;;; after a reset (erratum E5), the frames, and the hang behind an old hub (erratum E15).

(defpackage :rp2040-bus
  (:use :cl :words :core-state :chip-state :chip-parts :usb-controller)
  (:export #:bus-side #:make-bus-side #:copy-bus-side #:renew-bus-side #:bus-side-revision
           #:attach-bus-side #:read-chip-version #:read-bus-register #:follow-bus-store
           #:bus-side-show-count #:bus-side-longest-show))

(in-package :rp2040-bus)

(defconstant +length-of-reset+ 0.010d0)
(defconstant +wanted-rest+ 800d-6)
(defconstant +long-rest+ 3d-3)
(defconstant +frame+ 0.9998d-3 "The clock of the host runs a little faster than that of the board.")
(defconstant +end-of-frame+ 200d-6 "In this last part no packet of data may begin.")
(defconstant +first-frame+ 1700)
(defconstant +shift-of-frames+ 0.37d-3
  "The frames begin so much earlier after each reset, as at another computer.")

(defconstant +frame-began+ #x20000)
(defconstant +connection-changed+ #x2000)
(defconstant +rested+ #x4000)

(defconstant +pin-control+ #x7C "The control register of pin 15.")
(defconstant +shows-rest+ #x38008
  "Function 8, the driver off and the input high, with the bits at the places of the RP2350.")

(defstruct bus-side
  "Revision is 1 for B0 and B1 and 2 for B2. A busy device at the same hub leaves no rest. An old
hub hangs the controller. State is :apart, :in-reset or :connected. Rest-since is when the lines
came to rest, or NIL. Has-changed and has-rested are the events that wait. Frame-origin is when the
first frame began. Shown-since is when pin 15
began to show a bus at rest."
  (revision 2 :type (integer 1 2))
  (is-busy nil :type boolean)
  (has-old-hub nil :type boolean)
  (state :apart :type (member :apart :in-reset :connected))
  (reset-end 0d0 :type double-float)
  (rest-since nil :type moment)
  (has-changed nil :type boolean)
  (has-rested nil :type boolean)
  (frame-origin 0d0 :type double-float)
  (frame-read 0 :type integer)
  (shown-since nil :type moment)
  (show-count 0 :type integer)
  (longest-show 0d0 :type double-float))

(defun renew-bus-side (side)
  "The same chip at the same hub after a reset."
  (make-bus-side :revision (bus-side-revision side)
                 :is-busy (bus-side-is-busy side)
                 :has-old-hub (bus-side-has-old-hub side)))

(defun read-chip-version (side)
  (logior (ash (bus-side-revision side) 28) #x2926))

;;; What the controller sees on the lines

(defun is-at-own-pads (chip)
  (logbitp 0 (read-usb chip #x74)))

(defun holds-pull-up (chip)
  (and (logbitp 1 (read-usb chip #x7C)) (logbitp 2 (read-usb chip #x80))))

(defun shows-rest (chip)
  "Whether the controller looks at the pins of the chip, and pin 15 shows it a bus at rest."
  (when (logbitp 2 (read-usb chip #x74))
    (when (is-at-own-pads chip)
      (stop-run "the USB controller looks at its own pads and at the pins at once"))

    (unless (holds-pull-up chip)
      (stop-run "the pull up of D+ goes away with the pads, so the host sees the board leave"))

    (= (logand (held chip :io-bank0 +pin-control+) #x3F01F) +shows-rest+)))

(defun is-in-reset-pulse (side now)
  (< now (bus-side-reset-end side)))

(defun needs-rest (side)
  (= (bus-side-revision side) 1))

(defun sees-rest (chip side now)
  (or (shows-rest chip)
      (and (is-at-own-pads chip)
           (not (is-in-reset-pulse side now))
           (not (and (needs-rest side) (bus-side-is-busy side))))))

;;; The state of the connection

(defun count-frames (side now)
  "How many frames have begun, and as a second value the time since the last one did."
  (floor (- now (bus-side-frame-origin side)) +frame+))

(defun connect (side now)
  (setf (bus-side-state side) :connected)
  (setf (bus-side-has-changed side) t)
  (setf (bus-side-frame-read side) (values (count-frames side now))))

(defun leave-for-reset (chip side)
  (setf (bus-side-state side) :in-reset)
  (setf (bus-side-rest-since side) nil)
  (raise-reset chip))

(defun note-show (chip side now)
  "Measures how long pin 15 stands in for the bus."
  (let ((is-shown (shows-rest chip))
        (since (bus-side-shown-since side)))
    (cond ((and is-shown (null since))
           (setf (bus-side-shown-since side) now)
           (incf (bus-side-show-count side)))
          ((and since (not is-shown))
           (setf (bus-side-longest-show side)
                 (max (bus-side-longest-show side) (- now since)))
           (setf (bus-side-shown-since side) nil)))))

(defun find-wanted-rest (side)
  (if (needs-rest side) +wanted-rest+ 0d0))

(defun follow-rest (chip side now)
  (cond ((not (sees-rest chip side now)) (setf (bus-side-rest-since side) nil))
        ((null (bus-side-rest-since side)) (setf (bus-side-rest-since side) now))))

(defun find-due (chip side now)
  "When the state changes next if nobody does anything, or NIL."
  (let ((since (bus-side-rest-since side)))
    (cond ((and since (eq (bus-side-state side) :in-reset)) (+ since (find-wanted-rest side)))
          ((and since (shows-rest chip) (not (bus-side-has-rested side))) (+ since +long-rest+))
          ((is-in-reset-pulse side now) (bus-side-reset-end side)))))

(defun is-due (due now)
  (and due (>= now (- due 1d-10))))

(defun bring-up-to-date (chip side now)
  "Follows the lines up to the present time."
  (note-show chip side now)
  (follow-rest chip side now)

  (when (and (eq (bus-side-state side) :connected)
             (is-in-reset-pulse side now)
             (not (shows-rest chip)))
    (leave-for-reset chip side))

  (let ((since (bus-side-rest-since side)))
    (when (and (eq (bus-side-state side) :in-reset)
               since
               (is-due (+ since (find-wanted-rest side)) now))
      (connect side now))

    (when (and since (shows-rest chip) (is-due (+ since +long-rest+) now))
      (setf (bus-side-has-rested side) t))))

(defun begin-reset (chip side)
  "The host pulls both lines low for 10 ms."
  (let ((now (read-seconds chip)))
    (setf (bus-side-reset-end side) (+ now +length-of-reset+))
    (setf (bus-side-state side) :in-reset)
    (setf (bus-side-rest-since side) nil)
    (decf (bus-side-frame-origin side) +shift-of-frames+)
    (ask-for-time chip (bus-side-reset-end side))))

;;; Frames

(defun hears-host (chip side)
  (and (eq (bus-side-state side) :connected)
       (is-at-own-pads chip)
       (not (is-in-reset-pulse side (read-seconds chip)))))

(defun has-frame-begun (chip side)
  (and (hears-host chip side)
       (> (count-frames side (read-seconds chip)) (bus-side-frame-read side))))

(defun find-next-frame (chip side now)
  "When the start of a frame interrupts next, if the program listens."
  (when (and (hears-host chip side)
             (logtest (read-usb chip #x90) +frame-began+)
             (not (has-frame-begun chip side)))
    (+ (bus-side-frame-origin side) (* (1+ (count-frames side now)) +frame+))))

(defun check-offer (chip side endpoint)
  "Behind an old hub a packet of data at the end of a frame hangs the controller."
  (let ((left (- +frame+ (nth-value 1 (count-frames side (read-seconds chip))))))
    (when (and (bus-side-has-old-hub side)
               (is-for-data chip endpoint)
               (< left +end-of-frame+))
      (stop-run "the USB controller hangs: a packet of data began ~A us before the end of a frame"
                (write-fixed (* left 1d6) 0)))))

;;; Registers

(defun gather-events (chip side)
  (logior (if (has-frame-begun chip side) +frame-began+ 0)
          (if (bus-side-has-changed side) +connection-changed+ 0)
          (if (bus-side-has-rested side) +rested+ 0)))

(defun read-frame (chip side)
  "Gives the number of the frame, and forgets that it has begun."
  (let ((count (count-frames side (read-seconds chip))))
    (setf (bus-side-frame-read side) count)
    (mod (+ +first-frame+ count) 2048)))

(defun read-bus-register (chip side offset word)
  "The word that the RP2350 would give, changed where this chip has more to say."
  (case offset
    (#x48 (read-frame chip side))
    (#x50 (dpb (if (eq (bus-side-state side) :connected) 1 0) (byte 1 16)
               (dpb (if (bus-side-has-rested side) 1 0) (byte 1 4) word)))
    (t word)))

(defun follow-bus-store (chip side offset value)
  "Runs after each store to the controller or to the control of a pin."
  (when (eql offset #x50)
    (when (logbitp 16 value)
      (setf (bus-side-has-changed side) nil))

    (when (logbitp 4 value)
      (setf (bus-side-has-rested side) nil)))

  (let ((now (read-seconds chip)))
    (bring-up-to-date chip side now)

    (let ((due (find-earlier (find-due chip side now) (find-next-frame chip side now))))
      (when due
        (ask-for-time chip due)))))

;;; The part

(defun pass-bus-time (chip side now)
  (bring-up-to-date chip side now)
  (find-earlier (find-due chip side now) (find-next-frame chip side now)))

(defun attach-bus-side (chip side)
  (setf (usb-link (chip-usb chip))
        (make-bus-link :hears (lambda () (hears-host chip side))
                   :raised (lambda () (gather-events chip side))
                   :note-reset (lambda () (begin-reset chip side))
                   :note-offer (lambda (endpoint) (check-offer chip side endpoint))))
  (add-part chip (make-part :key :bus-side
                            :pass-time (lambda (now) (pass-bus-time chip side now)))))
