;;;; A computer at the other end of the USB cable. It asks what Linux asks a new serial port, opens
;;;; the port, reads what comes and sends what the test gives it. It stops the run when an answer
;;;; breaks the rules.

(defpackage :usb-host
  (:use :cl :words :octets :core-state :chip-state :stories :usb-descriptions :usb-controller)
  (:export #:host #:make-host #:host-chip #:host-story #:host-board #:host-card #:host-received
           #:host-log #:host-plan #:host-use-port
           #:plan #:make-plan #:plan-open-at #:plan-close-at #:plan-close-speed #:plan-to-send
           #:plan-send-at #:plan-typed
           #:connect-host #:tell-story #:follow-host #:read-host-time #:pause #:note-host
           #:take-output #:request #:make-request #:request-name #:ask #:set-speed
           #:open-port #:type-later))

(in-package :usb-host)

(defconstant +packet-size+ 64)
(defconstant +patience+ 0.5d0 "How long the host waits for an answer.")
(defconstant +packet-pause+ 60d-6)
(defconstant +idle-pause+ 500d-6)
(defconstant +address+ 5)
(defconstant +first-output-control+ #x90 "The control word of the endpoint that the log leaves by.")

(defstruct plan
  "What a program on the host does with the port. Typed holds what it sends at a time, as
(time . bytes), the earliest first."
  (open-at 0d0 :type double-float)
  (close-at nil :type moment)
  (close-speed 115200 :type word)
  (to-send (make-octets 0) :type octets)
  (send-at 0d0 :type double-float)
  (typed '() :type list))

(defstruct host
  "Received is what the program on the host has read, and log what the host did, as (time . text).
Use-port tells the part of the story after the board is known."
  (chip nil :type chip)
  (story (make-story) :type story)
  (address 0 :type (mod 128))
  (board (make-board) :type board)
  (card nil :type (or null octets))
  (received (make-output) :type vector)
  (log (make-array 16 :adjustable t :fill-pointer 0) :type vector)
  (plan (make-plan) :type plan)
  (use-port #'use-port :type function))

(defun read-host-time (host)
  (read-seconds (host-chip host)))

(defun pause (host seconds next)
  (wait (host-story host) seconds next))

(defun note-host (host control &rest arguments)
  (vector-push-extend (cons (read-host-time host) (apply #'format nil control arguments))
                      (host-log host)))

;;; Requests

(defstruct request
  "A request on endpoint 0. Bit 7 of the kind asks for an answer of at most size bytes. A request
without it may carry data."
  (name "" :type string)
  (kind 0 :type (unsigned-byte 8))
  (number 0 :type (unsigned-byte 8))
  (value 0 :type half)
  (index 0 :type half)
  (size 0 :type half)
  (data nil :type (or null octets)))

(defun encode-request (request)
  (let ((data (make-octets 8)))
    (setf (aref data 0) (request-kind request))
    (setf (aref data 1) (request-number request))
    (write-little data 2 2 (request-value request))
    (write-little data 4 2 (request-index request))
    (write-little data 6 2 (request-size request))
    data))

(defun try-until (host name act next)
  "Tries again and again until act gives something, and goes on with that."
  (let ((end (+ (read-host-time host) +patience+)))
    (labels ((try (time)
               (declare (ignore time))
               (let ((result (funcall act)))
                 (cond (result (funcall next result))
                       ((> (read-host-time host) end)
                        (stop-run "the host gives up: no answer to ~A" name))
                       (t (pause host +packet-pause+ #'try))))))
      (try nil))))

(defun take-first-packet (host request is-odd next)
  (try-until host (request-name request)
             (lambda () (take-packet (host-chip host) 0 is-odd))
             next))

(defun give-first-packet (host request data next)
  (try-until host (request-name request)
             (lambda () (give-packet (host-chip host) 0 t data))
             next))

(defun note-refusal (host request next)
  (note-host host "~A: refused" (request-name request))
  (funcall next nil))

(defun collect-answer (host request answer is-odd next)
  "Reads packets until one is short or all came. Goes on with the bytes, or NIL when the board
refuses."
  (if (>= (length answer) (request-size request))
      (funcall next answer)
      (in-turn
        (:then packet (take-first-packet host request is-odd))
        (if (eq packet :refused)
            (note-refusal host request next)
            (let ((longer (concatenate 'octets answer packet)))
              (in-turn
                (:then nil (pause host +packet-pause+))
                (if (< (length packet) +packet-size+)
                    (funcall next longer)
                    (collect-answer host request longer (not is-odd) next))))))))

(defun confirm-answer (host request answer next)
  (when (> (length answer) (request-size request))
    (stop-run "the answer to ~A is longer than the host asked for" (request-name request)))

  (in-turn
    (:then result (give-first-packet host request (make-octets 0)))
    (when (eq result :refused)
      (stop-run "the board refuses the end of ~A" (request-name request)))
    (:then nil (pause host +packet-pause+))
    (funcall next answer)))

(defun read-answer (host request next)
  (in-turn
    (:then answer (collect-answer host request (make-octets 0) t))
    (if answer
        (confirm-answer host request answer next)
        (funcall next nil))))

(defun send-data (host request next)
  "Goes on with whether the board took the data of the request."
  (if (null (request-data request))
      (funcall next t)
      (in-turn
        (:then result (give-first-packet host request (request-data request)))
        (if (eq result :refused)
            (note-refusal host request next)
            (in-turn
              (:then nil (pause host +packet-pause+))
              (funcall next t))))))

(defun read-end (host request next)
  "The board ends a request with an empty packet."
  (in-turn
    (:then packet (take-first-packet host request t))
    (cond ((eq packet :refused) (note-refusal host request next))
          ((plusp (length packet))
           (stop-run "the end of ~A carries bytes" (request-name request)))
          (t (in-turn
               (:then nil (pause host +packet-pause+))
               (funcall next packet))))))

(defun write-request (host request next)
  (in-turn
    (:then is-taken (send-data host request))
    (if is-taken
        (read-end host request next)
        (funcall next nil))))

(defun check-address (host)
  (let ((address (ldb (byte 7 0) (read-usb (host-chip host) 0))))
    (unless (= address (host-address host))
      (stop-run "the board listens at ~D and the host calls ~D" address (host-address host)))))

(defun ask (host request next)
  "Goes on with the bytes of the answer, or NIL when the board refuses."
  (check-address host)
  (begin-request (host-chip host) (encode-request request))

  (in-turn
    (:then nil (pause host 100d-6))
    (if (logbitp 7 (request-kind request))
        (read-answer host request next)
        (write-request host request next))))

(defun describe-part (host name value size next &optional (index 0))
  (ask host
       (make-request :name name :kind #x80 :number 6 :value value :index index :size size)
       next))

;;; How the host gets to know the board

(defun begin-bus (host next)
  (reset-bus (host-chip host))
  (setf (host-address host) 0)
  (pause host 0.05d0 next))

(defun give-address (host next)
  (in-turn
    (:then answer (ask host (make-request :name "the address" :number 5 :value +address+)))
    (unless answer
      (stop-run "the board refuses its address"))
    (setf (host-address host) +address+)
    (pause host 0.01d0 next)))

(defun read-configuration (host next)
  (in-turn
    (:then head (describe-part host "the head of the configuration" #x200 9))
    (:then whole (describe-part host "the configuration" #x200 (read-little head 2 2)))
    (:then again (describe-part host "the configuration, 255 bytes" #x200 255))
    (unless (equalp whole again)
      (stop-run "the board describes itself in two ways"))
    (check-configuration (host-board host) whole)
    (funcall next whole)))

(defun read-text (host name number next)
  "Text 0 has no language."
  (describe-part host name (logior #x300 number) 255 next (if (zerop number) 0 #x409)))

(defun read-texts (host numbers next)
  (if (null numbers)
      (funcall next nil)
      (destructuring-bind (number . others) numbers
        (if (and (zerop number) (board-names (host-board host)))
            (read-texts host others next)
            (in-turn
              (:then text (read-text host (format nil "text ~D" number) number))
              (check-text (host-board host) number text)
              (read-texts host others next))))))

(defun decode-hex (text)
  (let ((data (make-octets (floor (length text) 2))))
    (dotimes (index (length data) data)
      (setf (aref data index)
            (parse-integer text :start (* 2 index) :end (* 2 (1+ index)) :radix 16)))))

(defun keep-card (host text)
  "The name of a network card is its address in hexadecimal digits."
  (let* ((board (host-board host))
         (number (board-card-text board)))
    (check-text board number text)
    (setf (host-card host) (decode-hex (find-name board number)))))

(defun read-card (host next)
  (let ((number (board-card-text (host-board host))))
    (if (zerop number)
        (funcall next nil)
        (in-turn
          (:then text (read-text host "the name of the card" number))
          (if text
              (keep-card host text)
              (note-host host "the network card has not started"))
          (funcall next nil)))))

(defun choose-configuration (host next)
  (in-turn
    (:then answer (ask host (make-request :name "the configuration's choice" :number 9 :value 1)))
    (unless answer
      (stop-run "the board refuses its configuration"))
    (:then choice (ask host (make-request :name "the choice" :kind #x80 :number 8 :size 1)))
    (unless (equalp choice #(1))
      (stop-run "the board forgot its configuration"))
    (ask host (make-request :name "the state" :kind #x80 :size 2) next)))

(defun encode-speed (speed)
  "The speed of a serial port with 8 bits, no parity and one stop bit."
  (let ((data (make-octets 7)))
    (write-little data 0 4 speed)
    (setf (aref data 6) 8)
    data))

(defun set-speed (host speed next)
  (let ((data (encode-speed speed)))
    (in-turn
      (:then answer (ask host (make-request :name "the speed" :kind #x21 :number #x20 :size 7
                                            :data data)))
      (unless answer
        (stop-run "the board refuses a speed"))
      (:then back (ask host (make-request :name "the speed back" :kind #xA1 :number #x21 :size 7)))
      (unless (equalp back data)
        (stop-run "the board gives another speed back"))
      (funcall next nil))))

(defun note-names (host device)
  (let ((board (host-board host)))
    (note-host host "the host found ~A by ~A"
               (or (find-name board (aref device 15)) "")
               (or (find-name board (aref device 14)) ""))))

(defun tell-story (host)
  (let ((board (host-board host)))
    (in-turn
      (:then nil (begin-bus host))
      (:then device (describe-part host "the device, 64 bytes" #x100 64))
      (check-device board device)
      (:then nil (begin-bus host))
      (:then nil (give-address host))
      (:then again (describe-part host "the device" #x100 18))
      (check-device board again)
      (:then qualifier (describe-part host "the qualifier" #x600 10))
      (when qualifier
        (stop-run "a board of full speed must refuse to describe a second speed"))
      (:then configuration (read-configuration host))
      (:then nil (read-texts host (list 0 (aref device 15) (aref device 14) (aref device 16))))
      (:then nil (read-card host))
      (:then nil (choose-configuration host))
      (:then nil (set-speed host 9600))
      (note-names host device)
      (funcall (host-use-port host) host))))

;;; The serial port in use

(defstruct exchange
  "What goes over the open port. Part holds the bytes that no short packet has ended yet."
  (is-input-odd nil :type boolean)
  (is-output-odd nil :type boolean)
  (data (make-octets 0) :type octets)
  (part (make-octets 0) :type octets))

(defun take-output (host data)
  "Hands bytes from the board to the program on the host."
  (append-octets (host-received host) data)

  (let ((listener (listeners-data (chip-listeners (host-chip host)))))
    (when listener
      (funcall listener :usb data))))

(defun wait-for-opening (host next)
  (let ((left (- (plan-open-at (host-plan host)) (read-host-time host))))
    (cond ((plusp left)
           (when (is-offered (host-chip host) +first-output-control+)
             (stop-run "the board sends before a program opened the port"))

           (pause host (max left 1d-6) (lambda (time)
                                         (declare (ignore time))
                                         (wait-for-opening host next))))
          (t (funcall next nil)))))

(defun open-port (host next)
  (in-turn
    (:then nil (ask host (make-request :name "the port opens" :kind #x21 :number #x22 :value 3)))
    (:then nil (set-speed host 115200))
    (note-host host "the host opened the port")
    (funcall next nil)))

(defun keep-part (host exchange packet)
  (let ((part (concatenate 'octets (exchange-part exchange) packet)))
    (cond ((or (< (length packet) +packet-size+) (>= (length part) (* 2 +packet-size+)))
           (take-output host part)
           (setf (exchange-part exchange) (make-octets 0)))
          (t (setf (exchange-part exchange) part)))))

(defun take-log-packet (host exchange)
  "Takes a packet that the board offers. Gives whether there was one."
  (let ((packet (take-packet (host-chip host) 2 (exchange-is-input-odd exchange))))
    (when (eq packet :refused)
      (stop-run "the board refuses to send"))

    (when packet
      (setf (exchange-is-input-odd exchange) (not (exchange-is-input-odd exchange)))
      (keep-part host exchange packet)
      t)))

(defun take-typed (host exchange)
  (let ((plan (host-plan host)))
    (loop while (and (plan-typed plan)
                     (>= (read-host-time host) (car (first (plan-typed plan)))))
          do (setf (exchange-data exchange)
                   (concatenate 'octets
                                (exchange-data exchange)
                                (cdr (pop (plan-typed plan))))))))

(defun give-typed (host exchange)
  (let* ((data (exchange-data exchange))
         (count (min +packet-size+ (length data)))
         (is-odd (exchange-is-output-odd exchange)))
    (when (and (plusp count)
               (>= (read-host-time host) (plan-send-at (host-plan host)))
               (eq (give-packet (host-chip host) 2 is-odd (subseq data 0 count)) :taken))
      (setf (exchange-is-output-odd exchange) (not is-odd))
      (setf (exchange-data exchange) (subseq data count)))))

(defun is-open (host)
  (let ((close-at (plan-close-at (host-plan host))))
    (or (null close-at)
        (< (read-host-time host) close-at))))

(defun exchange-data-until-end (host exchange next)
  (if (is-open host)
      (let ((has-taken (take-log-packet host exchange)))
        (take-typed host exchange)
        (give-typed host exchange)
        (pause host
               (if (or has-taken (plusp (length (exchange-data exchange))))
                   +packet-pause+
                   +idle-pause+)
               (lambda (time)
                 (declare (ignore time))
                 (exchange-data-until-end host exchange next))))
      (funcall next nil)))

(defun set-last-speed (host next)
  (let ((speed (plan-close-speed (host-plan host))))
    (if (= speed 115200)
        (funcall next nil)
        (set-speed host speed next))))

(defun use-port (host)
  (let ((exchange (make-exchange :data (plan-to-send (host-plan host)))))
    (in-turn
      (:then nil (wait-for-opening host))
      (:then nil (open-port host))
      (:then nil (exchange-data-until-end host exchange))
      (:then nil (set-last-speed host))
      (:then nil (ask host (make-request :name "the port closes" :kind #x21 :number #x22)))
      (note-host host "the host closed the port"))))

(defun type-later (host seconds data)
  "Makes the program on the host send bytes at a time."
  (let ((plan (host-plan host)))
    (setf (plan-typed plan)
          (stable-sort (append (plan-typed plan) (list (cons seconds data)))
                       #'< :key #'car))))

;;; The cable

(defun pass-host-time (host now)
  (let ((story (host-story host)))
    (when (and (not (is-told story)) (is-connected (host-chip host)))
      (begin-story story 0.1d0 (lambda (time)
                                 (declare (ignore time))
                                 (tell-story host))))

    (go-on-with-story story now)))

(defun connect-host (chip host)
  (setf (host-story host) (make-story :read-time (lambda () (read-seconds chip))))
  (attach-host chip host (make-cable :pass-time (lambda (now) (pass-host-time host now))
                                     :unplug (lambda () (end-story (host-story host))))))

(defun follow-host (host earlier)
  "Goes on as the same computer after the board has started again."
  (let ((plan (host-plan host))
        (earlier-plan (host-plan earlier)))
    (setf (host-received host) (host-received earlier))
    (setf (host-log host) (host-log earlier))
    (setf (plan-open-at plan) (plan-open-at earlier-plan))
    (setf (plan-typed plan) (plan-typed earlier-plan))

    (let ((close-at (plan-close-at earlier-plan)))
      (when (and close-at (> close-at (read-host-time host)))
        (setf (plan-close-at plan) close-at)
        (setf (plan-close-speed plan) (plan-close-speed earlier-plan))))))
