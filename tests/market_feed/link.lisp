;;;; Talks to the card over UDP: one packet out, one answer back.

(require :sb-bsd-sockets)

(defparameter *card-host* #(127 0 0 1))

(defun open-link ()
  (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))

(defun list-packets (capture)
  "The packets of a capture, whose records hold a size and a count of two bytes each, low first."
  (loop with place = 0
        while (<= (+ place 4) (length capture))
        collect (let ((size (logior (aref capture place) (ash (aref capture (1+ place)) 8))))
                  (prog1 (subseq capture (+ place 4) (+ place 4 size))
                    (incf place (+ 4 size))))))

(defun ask-card (link port packet seconds)
  "Sends a packet and gives the answer, or nil when none comes within the seconds."
  (sb-bsd-sockets:socket-send link packet (length packet) :address (list *card-host* port))

  (let ((buffer (make-array 2048 :element-type '(unsigned-byte 8)))
        (descriptor (sb-bsd-sockets:socket-file-descriptor link)))
    (when (sb-sys:wait-until-fd-usable descriptor :input seconds)
      (multiple-value-bind (filled size) (sb-bsd-sockets:socket-receive link buffer 2048)
        (subseq filled 0 size)))))

(defun wait-for-answer (link port)
  "Sends a heartbeat, which changes nothing in the feed, until the card answers one."
  (let ((heartbeat (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace heartbeat (map 'vector #'char-code "20261224A1"))
    (setf (aref heartbeat 17) 1)

    (loop repeat 60
          thereis (ask-card link port heartbeat 0.5))))

(defun send-capture (port capture)
  "Sends each packet of a capture and gives the answers one after the other, or nil when one
never came."
  (let ((link (open-link))
        (answers (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (unwind-protect
         (when (wait-for-answer link port)
           (dolist (packet (list-packets capture) answers)
             (let ((answer (ask-card link port packet 3)))
               (unless answer
                 (return nil))

               (loop for byte across answer
                     do (vector-push-extend byte answers)))))
      (sb-bsd-sockets:socket-close link))))
