;;;; The input and the two outputs of a program, and who takes what comes out.

(defpackage :ves-base/channels
  (:use :cl :ves-base/buckets :ves-base/system-calls :ves-base/texts)
  (:export #:open-channels #:choose-taker #:close-descriptor
           #:feed #:feed-descriptor #:feed-is-last #:refill-feed #:send-some #:has-pending-input
           #:close-feed #:close-finished-feed
           #:channel #:channel-descriptor #:channel-bucket #:read-channel #:discard-channel
           #:close-channel))

(in-package :ves-base/channels)

(defconstant most-kept (* 100 1024 1024) "The bytes of one output that a driver keeps whole.")

(defconstant safe-write 4096 "A pipe that is ready to write to takes so many bytes without a wait.")

;; With --script the signal would end the driver when a program closes its input early.
(sb-sys:enable-interrupt sb-unix:sigpipe (constantly nil))

(defstruct feed
  "What still has to go to the input. With is-last the input closes after it."
  descriptor
  (bytes (make-bytes 0))
  (sent 0)
  is-last)

(defstruct channel
  "An output. The taker gets the bucket after each read, and true with the last."
  descriptor
  (bucket (make-bucket))
  taker)

(defun close-descriptor (descriptor)
  (when descriptor
    (sb-posix:close descriptor))

  nil)

(defun encode-input (input)
  (etypecase input
    ((or null (eql :open)) (make-bytes 0))
    (string (encode-text input))
    (vector (coerce input 'bytes))))

(defun has-pending-input (feed)
  (< (feed-sent feed) (length (feed-bytes feed))))

(defun close-feed (feed)
  "What is not sent yet is dropped."
  (setf (feed-descriptor feed) (close-descriptor (feed-descriptor feed)))
  (setf (feed-sent feed) (length (feed-bytes feed))))

(defun close-finished-feed (feed)
  (when (and (feed-is-last feed) (feed-descriptor feed) (not (has-pending-input feed)))
    (close-feed feed)))

(defun refill-feed (feed input)
  "Puts a text or bytes into a feed that is all sent. A closed one drops them."
  (when (feed-descriptor feed)
    (setf (feed-bytes feed) (encode-input input))
    (setf (feed-sent feed) 0)))

(defun send-some (feed)
  "Sends what the pipe takes at once. A program that no longer reads closes the feed."
  (let* ((bytes (feed-bytes feed))
         (start (feed-sent feed))
         (end (min (length bytes) (+ start safe-write))))
    (handler-case (incf (feed-sent feed) (write-part (feed-descriptor feed) bytes start end))
      (sb-posix:syscall-error (refusal)
        (unless (= (sb-posix:syscall-errno refusal) sb-posix:epipe)
          (error refusal))

        (close-feed feed)))))

(defun close-channel (channel)
  (setf (channel-descriptor channel) (close-descriptor (channel-descriptor channel))))

(defun read-channel (channel)
  (let* ((bucket (channel-bucket channel))
         (is-last (zerop (fill-bucket bucket (channel-descriptor channel)))))
    (when is-last
      (close-channel channel))

    (funcall (channel-taker channel) bucket is-last)))

(defun discard-channel (channel)
  "From here on all that comes is dropped."
  (setf (channel-taker channel) (lambda (bucket is-last)
                                  (declare (ignore is-last))

                                  (drop-content bucket))))

(defun make-keeper (words options)
  "Leaves all in the bucket, up to a limit so that no program fills the memory. The fault on more
than that names the options that help."
  (lambda (bucket is-last)
    (declare (ignore is-last))

    (when (> (bucket-size bucket) most-kept)
      (error "~A printed more than ~D bytes, so it needs ~A" (first words) most-kept options))))

(defun make-line-taker (take-line)
  (lambda (bucket is-last)
    (loop for line = (take-line bucket :is-last is-last)
          while line
          do (funcall take-line line))))

(defun make-piece-taker (take-piece)
  (lambda (bucket is-last)
    (declare (ignore is-last))

    (unless (zerop (bucket-size bucket))
      (funcall take-piece (take-content bucket)))))

(defun choose-taker (words take-line take-piece options)
  "The options are the names of the two functions as the driver knows them, for a fault."
  (cond (take-line (make-line-taker take-line))
        (take-piece (make-piece-taker take-piece))
        (t (make-keeper words options))))

(defun open-feed (input)
  "The feed and the end for the program. NIL as input gives a closed feed and no end."
  (if input
      (multiple-value-bind (reader writer) (open-pipe)
        (values (make-feed :descriptor writer
                           :bytes (encode-input input)
                           :is-last (not (eq input :open)))
                reader))
      (values (make-feed :is-last t) nil)))

(defun open-channel (taker)
  "The channel and the end for the program."
  (multiple-value-bind (reader writer) (open-pipe)
    (values (make-channel :descriptor reader :taker taker) writer)))

(defun open-channels (input output-taker errors-taker)
  "The feed, the channels of the output and the errors, and a list of the program's three ends."
  (multiple-value-bind (feed input-end) (open-feed input)
    (multiple-value-bind (output output-end) (open-channel output-taker)
      (multiple-value-bind (errors errors-end) (open-channel errors-taker)
        (values feed output errors (list input-end output-end errors-end))))))
