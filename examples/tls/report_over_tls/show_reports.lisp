;;;; Shows what the board reports: a small MQTT broker for one board, behind TLS 1.3 by OpenSSL.
;;;; show_reports.lisp [ADDRESS], which is 10.7.0.2 when it is left out, as the board gives it.

(require :sb-bsd-sockets)
(require :sb-posix)

(defparameter *folder* (directory-namestring *load-truename*))
(defparameter *secret-file* (concatenate 'string *folder* "src/secret.ves"))
(defparameter *usual-address* "10.7.0.2")
(defparameter *port* 8883)

(defconstant +connect+ 1)
(defconstant +connect-answer+ 2)
(defconstant +message+ 3)
(defconstant +message-answer+ 4)
(defconstant +ping+ 12)
(defconstant +ping-answer+ 13)
(defconstant +goodbye+ 14)
(defparameter *plain-end* "unexpected eof while reading"
  "What OpenSSL says of a stream that ends without a goodbye of TLS.")

(define-condition stream-ended (error) ())

(defstruct packet
  kind
  flags
  body)

(defun read-file (path)
  (with-open-file (file path :external-format :utf-8)
    (let* ((text (make-string (file-length file)))
           (count (read-sequence text file)))

      (subseq text 0 count))))

(defun find-name (text)
  "The name of the board stands between the first two quotes behind the word name."
  (let* ((place (search "name: [u8;" text))
         (first-quote (position #\" text :start place))
         (last-quote (position #\" text :start (1+ first-quote))))

    (subseq text (1+ first-quote) last-quote)))

(defun find-secret-digits (text)
  "The digits of all bytes that are written as 0x3B, one after the other."
  (with-output-to-string (digits)
    (loop for place = (search "0x" text) then (search "0x" text :start2 (1+ place))
          while place
          do (write-string text digits :start (+ place 2) :end (+ place 4)))))

(defun start-tls (address name secret-digits)
  "OpenSSL takes one stream, opens its seal, and passes the bytes on in both directions."
  (sb-ext:run-program
   "openssl"
   (list
    "s_server"
    "-accept" (format nil "~A:~D" address *port*)
    "-naccept" "1"
    "-tls1_3"
    "-nocert"
    "-quiet"
    "-psk_identity" name
    "-psk" secret-digits)
   :search t
   :input :stream
   :output :stream
   :error :stream
   :external-format :latin-1
   :wait nil))

(defun read-one-byte (input)
  (let ((letter (read-char input nil)))
    (unless letter
      (error 'stream-ended))

    (char-code letter)))

(defun read-size (input)
  "Seven bits in each byte, the lowest first (MQTT 3.1.1, 2.2.3)."
  (loop for shift from 0 to 21 by 7
        for byte = (read-one-byte input)
        sum (ash (logand byte #x7F) shift)
        while (>= byte #x80)))

(defun read-packet (input)
  (let* ((first-byte (read-one-byte input))
         (size (read-size input))
         (body (make-array size :element-type '(unsigned-byte 8))))

    (dotimes (index size)
      (setf (aref body index) (read-one-byte input)))

    (make-packet :kind (ash first-byte -4) :flags (logand first-byte 15) :body body)))

(defun send-bytes (output &rest bytes)
  (dolist (byte bytes)
    (write-char (code-char byte) output))

  (finish-output output))

(defun read-text (bytes)
  (sb-ext:octets-to-string bytes :external-format '(:utf-8 :replacement #\ufffd)))

(defun show-message (output packet)
  "Prints a message, and confirms it when the board waits for that."
  (let* ((body (packet-body packet))
         (topic-end (+ 2 (ash (aref body 0) 8) (aref body 1)))
         (is-awaited (logtest (packet-flags packet) #b0110))
         (words-start (if is-awaited (+ topic-end 2) topic-end)))

    (when (> words-start (length body))
      (error 'stream-ended))

    (when is-awaited
      (send-bytes
       output
       (ash +message-answer+ 4)
       2
       (aref body topic-end)
       (aref body (1+ topic-end))))

    (format
     t
     "~A ~A~%"
     (read-text (subseq body 2 topic-end))
     (read-text (subseq body words-start)))

    (finish-output)))

(defun greet (output)
  (send-bytes output (ash +connect-answer+ 4) 2 0 0)
  (format t "the board is there, over TLSv1.3~%")
  (finish-output))

(defun wait-for-end (input)
  "The board closes the stream itself after its goodbye (MQTT 3.1.1, 3.14.4)."
  (loop while (read-char input nil)))

(defun serve (input output)
  (loop for packet = (read-packet input)
        for kind = (packet-kind packet)
        until (= kind +goodbye+)
        do (cond
             ((= kind +connect+) (greet output))
             ((= kind +message+) (show-message output packet))
             ((= kind +ping+) (send-bytes output (ash +ping-answer+ 4) 0))))

  (wait-for-end input))

(defun split-at-colons (line)
  (loop for start = 0 then (1+ end)
        for end = (position #\: line :start start)
        collect (subseq line start end)
        while end))

(defun find-reason (process)
  "The words of OpenSSL stand in the sixth part of its line, such as binder does not verify."
  (or (loop for line = (read-line (sb-ext:process-error process) nil)
            while line
            when (and (search ":error:" line) (not (search *plain-end* line)))
              return (sixth (split-at-colons line)))
      "the stream ended"))

(defun stop-tls (process)
  (when (sb-ext:process-alive-p process)
    (sb-ext:process-kill process sb-posix:sigterm))

  (sb-ext:process-wait process)
  (sb-ext:process-close process))

(defun serve-one-stream (address name secret-digits)
  (let ((process (start-tls address name secret-digits)))
    (unwind-protect
         (handler-case
             (serve (sb-ext:process-output process) (sb-ext:process-input process))

           ((or stream-ended stream-error) ()
             (format t "the board is gone: ~A~%" (find-reason process))
             (finish-output)))

      (stop-tls process))))

(defun check-address (address)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)

    (handler-case
        (sb-bsd-sockets:socket-bind
         socket
         (sb-bsd-sockets:make-inet-address address)
         *port*)

      (sb-bsd-sockets:socket-error (problem)
        (format *error-output* "~A, port ~D: ~A~%" address *port* problem)
        (sb-ext:exit :code 1 :abort t)))

    (sb-bsd-sockets:socket-close socket)))

(defun serve-all (address)
  (check-address address)

  (let* ((text (read-file *secret-file*))
         (name (find-name text))
         (secret-digits (find-secret-digits text)))

    (format t "waiting for the board on ~A, port ~D~%" address *port*)
    (finish-output)

    (loop (serve-one-stream address name secret-digits))))

(defun main ()
  (handler-case (serve-all (or (second sb-ext:*posix-argv*) *usual-address*))
    (sb-sys:interactive-interrupt ()
      (terpri)
      (sb-ext:exit :code 0 :abort t))))

(main)
