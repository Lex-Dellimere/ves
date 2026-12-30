;;;; A Pico 2 or a Pico that the test plays: it shows a drive, takes a program and starts it.

(defpackage :played-board
  (:use :cl :ves-base :checks :private-view :drives :serial-ports)
  (:import-from :octets #:read-little)
  (:shadow #:show-drive #:show-port)
  (:export #:played-board #:make-played-board #:played-board-folder #:played-board-port
           #:played-board-taken #:played-board-typed #:played-board-touch-count
           #:played-board-start-program #:played-board-follow-port
           #:with-board-lock #:find-drive #:show-drive #:take-drive-away #:show-port
           #:take-port-away #:keep-typed #:come-back-as-drive #:start-playing #:stop-playing))

(in-package :played-board)

(defconstant +block-size+ 512)
(defconstant +count-place+ 24 "Where a block of UF2 says how many there are.")

(defstruct played-board
  "Taken holds the program that the board took, typed what came over the port, and touch-count how
often the port was closed at 1200 baud. Start-program gets the board once it has a program, and
follow-port gets it again and again while there is a port. Drive-options hold what the drive of this
board has of its own."
  folder
  (lock (sb-thread:make-mutex :name "board"))
  (drives '())
  (drive-options '())
  port
  taken
  (typed (encode-text ""))
  (touch-count 0)
  start-program
  (follow-port (constantly nil))
  thread
  (is-live t)
  fault)

(defmacro with-board-lock ((board) &body body)
  "What the test and the board do to the drives and the port takes turns."
  `(sb-thread:with-recursive-lock ((played-board-lock ,board))
     ,@body))

;;; What the computer sees

(defun find-drive (board &optional (device "sdz"))
  (find device (played-board-drives board) :key #'drive-device :test #'string=))

(defun show-drive (board &rest options)
  "The options are those of drives:show-drive, and go before those of the board."
  (with-board-lock (board)
    (push (apply #'drives:show-drive
                 (played-board-folder board)
                 (append options (played-board-drive-options board)))
          (played-board-drives board))))

(defun take-drive-away (board)
  (with-board-lock (board)
    (let ((drive (find-drive board)))
      (setf (played-board-drives board) (remove drive (played-board-drives board)))
      (hide-drive drive))))

(defun show-port (board &rest options)
  "The options are those of serial-ports:show-port."
  (with-board-lock (board)
    (setf (played-board-port board)
          (apply #'serial-ports:show-port (played-board-folder board) options))))

(defun take-port-away (board)
  (with-board-lock (board)
    (let ((port (played-board-port board)))
      (when port
        (setf (played-board-port board) nil)
        (hide-port port)))))

(defun come-back-as-drive (board)
  "The chip has gone into its loader because the port was closed at 1200 baud."
  (incf (played-board-touch-count board))
  (sleep 0.4)
  (show-drive board))

(defun keep-typed (board bytes)
  (setf (played-board-typed board)
        (concatenate '(vector (unsigned-byte 8)) (played-board-typed board) bytes)))

;;; What the chip does by itself

(defun mount-when-asked (board)
  "The program udisksctl of the test leaves a file when somebody wants the drive mounted."
  (let ((wish (join-path (played-board-folder board) "please_mount"))
        (drive (find-drive board)))
    (when (and drive (is-file wish))
      (delete-path wish)
      (mount-drive drive))))

(defun is-whole-program (bytes)
  "Whether as many blocks have come as the first one says."
  (and (>= (length bytes) +block-size+)
       (= (length bytes) (* +block-size+ (read-little bytes +count-place+ 4)))))

(defun find-whole-program (board)
  (let* ((drive (find-drive board))
         (path (and drive (join-path (drive-place drive) "program.uf2"))))
    (when (and path (is-file path))
      (let ((bytes (read-bytes path)))
        (and (is-whole-program bytes)
             bytes)))))

(defun take-program (board)
  "A whole program on the drive starts, as on the chip."
  (let ((bytes (find-whole-program board)))
    (when bytes
      (setf (played-board-taken board) bytes)
      (take-drive-away board)
      (funcall (played-board-start-program board) board))))

(defun do-turn (board)
  (mount-when-asked board)
  (take-program board)

  (when (played-board-port board)
    (funcall (played-board-follow-port board) board)))

(defun play (board)
  (handler-case (loop while (played-board-is-live board)
                      do (with-board-lock (board)
                           (do-turn board))
                         (sleep 0.03))
    (error (problem)
      (setf (played-board-fault board) (princ-to-string problem)))))

(defun start-playing (board)
  (setf (played-board-thread board)
        (sb-thread:make-thread #'play :name "board" :arguments (list board))))

(defun stop-playing (board)
  "It is a fault when the board had one."
  (setf (played-board-is-live board) nil)
  (sb-thread:join-thread (played-board-thread board))
  (check-same "a fault of the played board" (played-board-fault board) nil))
