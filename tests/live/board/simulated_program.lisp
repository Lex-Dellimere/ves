;;;; Runs the very bytes that lie on the drive on the simulated chip, and joins its USB port to the
;;;; port of the played board.

(defpackage :simulated-program
  (:use :cl :stories :pace :serial-ports :played-board :lateness)
  (:shadowing-import-from :played-board #:show-port)
  (:import-from :ves-base #:join-path #:write-bytes)
  (:import-from :octets #:octets #:make-octets)
  (:import-from :core-state #:run-stopped #:stop-reason #:stop-run #:+never+)
  (:import-from :core-run #:run-core)
  (:import-from :chip-state #:chip-core #:chip-world #:world-end)
  (:import-from :watchdog #:+loader-reset+)
  (:import-from :usb-controller #:take-packet #:give-packet)
  (:import-from :usb-descriptions #:board-names #:board-product #:board-product-text #:find-name)
  (:import-from :usb-host #:make-host #:host-chip #:host-board #:host-use-port #:connect-host
                #:read-host-time #:pause #:open-port #:set-speed #:ask #:make-request)
  (:import-from :uf2-image #:load-uf2)
  (:import-from :pico2 #:start-program)
  (:import-from :rp2040 #:make-chip-for)
  (:export #:simulated-program #:make-simulated-program #:make-simulated-board
           #:simulated-program-names #:simulated-program-is-silent #:simulated-program-lateness
           #:simulated-program-end))

(in-package :simulated-program)

(defconstant +endpoint+ 2)
(defconstant +packet-size+ 64)
(defconstant +packet-pause+ 60d-6)
(defconstant +idle-pause+ 500d-6)
(defconstant +longest-run+ 1000d0)

(defstruct simulated-program
  "Names holds the texts by which the board made itself known. A silent cable loses all that is sent
to the board. End is why the chip stopped."
  (names '())
  is-silent
  lateness
  end)

(defstruct cable
  "The open port. Waiting holds what the board has not taken yet."
  host
  board
  program
  pace
  is-open
  is-input-odd
  is-output-odd
  (waiting (make-octets 0)))

(defun find-port (cable)
  (played-board-port (cable-board cable)))

(defun find-chip (cable)
  (host-chip (cable-host cable)))

;;; What a program does to the port, which the board has to be told

(defun open-when-asked (cable next)
  "A program that has set a speed has opened the port."
  (if (or (cable-is-open cable)
          (= (read-speed (find-port cable)) sb-posix:b9600))
      (funcall next nil)
      (in-turn
        (:then nil (open-port (cable-host cable)))
        (setf (cable-is-open cable) t)
        (funcall next nil))))

(defun close-when-asked (cable next)
  (let ((host (cable-host cable)))
    (if (= (read-speed (find-port cable)) sb-posix:b1200)
        (in-turn
          (:then nil (set-speed host 1200))
          (:then nil (ask host (make-request :name "the port closes" :kind #x21 :number #x22)))
          (pause host 1d0 next))
        (funcall next nil))))

;;; The bytes

(defun take-from-board (cable)
  "Hands a packet of the board on. Gives whether there was one."
  (let ((packet (take-packet (find-chip cable) +endpoint+ (cable-is-input-odd cable)))
        (lateness (simulated-program-lateness (cable-program cable))))
    (when (eq packet :refused)
      (stop-run "the board refuses to send"))

    (when packet
      (setf (cable-is-input-odd cable) (not (cable-is-input-odd cable)))

      (if lateness
          (keep-answer lateness packet)
          (write-port (find-port cable) packet))

      t)))

(defun collect-waiting (cable)
  (setf (cable-waiting cable)
        (concatenate 'octets (cable-waiting cable) (read-port (find-port cable)))))

(defun give-to-board (cable)
  (let* ((waiting (cable-waiting cable))
         (count (min +packet-size+ (length waiting)))
         (is-odd (cable-is-output-odd cable)))
    (when (and (plusp count)
               (eq (give-packet (find-chip cable) +endpoint+ is-odd (subseq waiting 0 count))
                   :taken))
      (setf (cable-is-output-odd cable) (not is-odd))
      (setf (cable-waiting cable) (subseq waiting count)))))

(defun is-held-back (cable)
  "Whether the lateness keeps the bytes from the board. If not, it lets some answers go."
  (let ((lateness (simulated-program-lateness (cable-program cable))))
    (cond ((null lateness) nil)
          ((lets-in lateness (cable-waiting cable))
           (write-port (find-port cable) (take-answers lateness))
           nil)
          (t t))))

(defun pass-bytes (cable)
  "Gives whether more may come at once."
  (let ((has-packet (and (cable-is-open cable)
                         (take-from-board cable))))
    (collect-waiting cable)

    (unless (is-held-back cable)
      (give-to-board cable)
      (keep-pace (cable-pace cable) (read-host-time (cable-host cable)))

      (or has-packet
          (plusp (length (cable-waiting cable)))))))

(defun lose-bytes (cable)
  (read-port (find-port cable))
  (sleep 0.01)
  nil)

(defun follow-cable (cable)
  (in-turn
    (:then nil (open-when-asked cable))
    (:then nil (close-when-asked cable))
    (let ((is-busy (if (simulated-program-is-silent (cable-program cable))
                       (lose-bytes cable)
                       (pass-bytes cable))))
      (pause (cable-host cable)
             (if is-busy +packet-pause+ +idle-pause+)
             (lambda (time)
               (declare (ignore time))
               (follow-cable cable))))))

(defun use-port (host board program)
  "The computer knows the board by now, and shows its port."
  (let* ((known (host-board host))
         (names (loop for (nil name) on (board-names known) by #'cddr
                      collect name)))
    (setf (simulated-program-names program) names)
    (show-port board
               :maker (if (member "Ves" names :test #'equal) "Ves" "somebody else")
               :product (format nil "~(~4,'0x~)" (board-product known))
               :product-name (find-name known (board-product-text known)))
    (follow-cable (make-cable :host host
                              :board board
                              :program program
                              :pace (begin-pace (read-host-time host))))))

;;; The run

(defun write-taken-program (board)
  "Gives the path."
  (let ((path (join-path (played-board-folder board) "taken.uf2")))
    (write-bytes path (played-board-taken board))

    path))

(defun run-until-stop (chip)
  "Gives why the chip stopped."
  (handler-case (run-core (chip-core chip) +never+)
    (run-stopped (stop)
      (stop-reason stop))
    (error (problem)
      (format nil "the simulation broke off: ~A" problem))))

(defun simulate (board program)
  (let* ((path (write-taken-program board))
         (chip (make-chip-for path))
         (host (make-host :chip chip)))
    (setf (host-use-port host) (lambda (host)
                                 (use-port host board program)))
    (connect-host chip host)
    (setf (world-end (chip-world chip)) +longest-run+)
    (load-uf2 chip path)
    (start-program chip)
    (setf (simulated-program-end program) (run-until-stop chip))
    (take-port-away board)

    (when (string= (simulated-program-end program) +loader-reset+)
      (come-back-as-drive board))))

(defun make-simulated-board (folder program &key drive-options)
  (make-played-board :folder folder
                     :drive-options drive-options
                     :start-program (lambda (board)
                                      (sb-thread:make-thread #'simulate
                                                             :name "chip"
                                                             :arguments (list board program)))))
