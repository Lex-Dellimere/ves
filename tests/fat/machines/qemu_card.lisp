;;;; The SD card of QEMU behind the SPI controller of its board sifive_u.

(in-package :card-tests)

(defparameter *select-register* #x10050018)
(defparameter *send-register* #x10050048)
(defparameter *receive-register* #x1005004C)

(defparameter *ask-size* #x49)
(defparameter *ask-state* #x4D)

(defparameter *longest-answer* 60
  "The seconds that a program may take for a line.")

(defstruct card
  "spoken holds the first bytes since the card was selected, and reply what is left of an own one."
  program
  (selection :unknown)
  own-replies
  reply
  spoken)

(defun tell-line (program words)
  (send-input program (format nil "~a~%" words)))

(defun hear-line (program)
  "Gives the next line of a program. Its end is an error."
  (or (read-output-line program :seconds *longest-answer*)
      (error "a program ended in the middle of the talk")))

(defun add-up-wire (octets)
  "Gives the sum with 16 bits that stands behind a block on the wire."
  (let ((total 0))
    (loop for byte across octets
          do (setf total (logxor total (ash byte 8)))

             (loop repeat 8
                   do (setf total
                            (logand #xFFFF
                                    (logxor (ash total 1)
                                            (if (logbitp 15 total) #x1021 0))))))

    total))

(defun describe-large (size)
  "Gives the 16 bytes in which a card that counts blocks tells its size."
  (let ((described (make-octets 16))
        (count (1- (ash size -19))))
    (setf (aref described 0) #x40)
    (setf (aref described 7) (ldb (byte 8 16) count))
    (setf (aref described 8) (ldb (byte 8 8) count))
    (setf (aref described 9) (ldb (byte 8 0) count))

    described))

(defun describe-small (size)
  "Gives the 16 bytes in which a card that counts bytes tells its size, in steps of 256 KB."
  (let ((described (make-octets 16))
        (count (1- (ash size -18))))
    (setf (aref described 5) 9)
    (setf (aref described 6) (ldb (byte 2 10) count))
    (setf (aref described 7) (ldb (byte 8 2) count))
    (setf (aref described 8) (ash (ldb (byte 2 0) count) 6))
    (setf (aref described 9) 3)
    (setf (aref described 10) #x80)

    described))

(defun reply-with-size (size)
  "Gives all bytes with which a card answers the question for its size."
  (let* ((described (if (> size (ash 1 31)) (describe-large size) (describe-small size)))
         (sum (add-up-wire described)))
    (append (make-list 6 :initial-element #xFF)
            (list #xFF #x00 #xFF #xFE)
            (coerce described 'list)
            (list (ash sum -8) (logand sum #xFF)))))

(defun list-qemu-words (path)
  (list (find-program "qemu-system-riscv64") "-machine" "sifive_u" "-S"
        "-qtest" "stdio" "-qtest-log" "none" "-display" "none" "-bios" "none"
        "-serial" "null" "-monitor" "none"
        "-drive" (join-text "if=sd,format=raw,file=" path)))

(defun list-own-replies (size)
  "QEMU 10.0 takes both commands for wrong ones, so the test answers them itself."
  (list (cons *ask-size* (reply-with-size size))
        (cons *ask-state* (append (make-list 7 :initial-element #xFF) '(0 0)))))

(defun ask-card (card words)
  "Gives QEMU a command, and gives the words of its answer."
  (tell-line (card-program card) words)

  (loop for line = (hear-line (card-program card))
        when (starts-with "OK" line)
          return (rest (split-words line))))

(defun select-card (card is-selected)
  (unless (eq is-selected (card-selection card))
    (ask-card card (format nil "writel 0x~x ~a" *select-register* (if is-selected 2 0)))
    (setf (card-selection card) is-selected)))

(defun note-spoken (card is-selected byte)
  "Keeps the first bytes since the card was selected, and finds the own reply to a command."
  (let ((before (card-spoken card)))
    (setf (card-spoken card)
          (when is-selected
            (append (subseq before 0 (min 2 (length before))) (list byte)))))

  (when (and (= (length (card-spoken card)) 2) (= (first (card-spoken card)) #xFF))
    (setf (card-reply card) (rest (assoc byte (card-own-replies card))))))

(defun trade-on-wire (card is-selected byte)
  "Moves one byte each way through the registers of the controller."
  (select-card card is-selected)
  (ask-card card (format nil "writel 0x~x 0x~x" *send-register* byte))

  (let ((answer (first (ask-card card (format nil "readl 0x~x" *receive-register*)))))
    (logand #xFF (parse-integer answer :start 2 :radix 16))))

(defun trade-byte (card is-selected byte)
  "Gives the byte that comes back for one byte, with the select pin low or high."
  (note-spoken card is-selected byte)

  (if (card-reply card)
      (pop (card-reply card))
      (trade-on-wire card is-selected byte)))
