;;;; What comes to a board from outside, one input in a line: its time in seconds, and
;;;; drive PIN high|low, voltage PIN VOLTS, speed PORT BAUD [FORM] or receive PORT "BYTES".

(defpackage :board-inputs
  (:use :cl :octets :chip-state :serial-port :usb-host :pico2 :options :quoted-text)
  (:export #:input #:input-line #:input-seconds #:input-name #:input-target
           #:read-input #:read-inputs #:give-inputs))

(in-package :board-inputs)

(defstruct input
  (line "" :type string)
  (seconds 0d0 :type double-float)
  (name "" :type string)
  (target nil)
  (value nil))

;;; Words of a line

(defun is-digits (text)
  (and (plusp (length text))
       (every #'digit-char-p text)))

(defun is-plain-number (text)
  "Whether a text is digits, with a point and more digits behind them or without."
  (let ((point (position #\. text)))
    (if point
        (and (is-digits (subseq text 0 point))
             (is-digits (subseq text (1+ point))))
        (is-digits text))))

(defun split-line (line)
  "The time, the name, the target and the rest of a line, which one space keeps apart, or NIL."
  (let* ((text (string-trim '(#\Space #\Tab #\Newline #\Return) line))
         (first (position #\Space text))
         (second (and first (position #\Space text :start (1+ first))))
         (third (and second (position #\Space text :start (1+ second)))))
    (when third
      (list (subseq text 0 first)
            (subseq text (1+ first) second)
            (subseq text (1+ second) third)
            (subseq text (1+ third))))))

(defun find-port (name ports)
  (cdr (assoc name ports :test #'string=)))

(defparameter *serial-ports* '(("UART0" . :uart0) ("UART1" . :uart1)))
(defparameter *all-ports* (acons "USB" :usb *serial-ports*))

;;; The value of each kind of input. Each reader gives the target and the value, or NIL.

(defun read-drive (target value)
  (let ((level (position value '("low" "high") :test #'string=)))
    (when (and level (is-digits target) (< (parse-integer target) +pin-count+))
      (values (parse-integer target) level))))

(defun read-voltage (target value)
  (when (and (member target '("26" "27" "28" "29") :test #'string=)
             (is-plain-number value)
             (<= (read-decimal value) 33/10))
    (values (parse-integer target) (read-number value))))

(defun is-speed (text)
  (and (is-digits text)
       (<= (length text) 7)
       (char/= (char text 0) #\0)))

(defun read-speed (target value)
  "The value is the speed and the form of the other end, which is 8N1 when none is written."
  (destructuring-bind (speed &optional (name "8N1") &rest others) (uiop:split-string value)
    (let ((form (find-form name)))
      (when (and (find-port target *serial-ports*) (is-speed speed) form (null others))
        (values (find-port target *serial-ports*)
                (cons (parse-integer speed) form))))))

(defun read-received (target value)
  (let ((data (read-quoted value)))
    (when (and data (find-port target *all-ports*))
      (values (find-port target *all-ports*) data))))

(defparameter *readers*
  '(("drive" . read-drive) ("voltage" . read-voltage) ("speed" . read-speed)
    ("receive" . read-received)))

(defun read-input (line)
  "The input in a line of a trace, or NIL when the line holds none."
  (destructuring-bind (&optional seconds name target value) (split-line line)
    (let ((reader (cdr (assoc name *readers* :test #'equal))))
      (when (and reader (is-plain-number seconds))
        (multiple-value-bind (target value) (funcall reader target value)
          (and target
               (make-input :line line
                           :seconds (read-number seconds)
                           :name name
                           :target target
                           :value value)))))))

(defun names-input (line)
  "Whether the second word of a line is the name of an input."
  (let ((words (remove "" (uiop:split-string line) :test #'string=)))
    (assoc (second words) *readers* :test #'equal)))

(defun read-inputs (path)
  "The inputs of a file. Lines of a trace that hold none are passed over."
  (loop for line in (uiop:read-file-lines path)
        for number from 1
        for input = (read-input line)
        when input
          collect input
        when (and (null input) (names-input line))
          do (error 'usage-error
                    :text (format nil "line ~D of ~A can't be read" number path))))

;;; Inputs for a chip

(defun change-other-end (chip input)
  (let ((world (chip-world chip))
        (port (input-target input)))
    (destructuring-bind (speed . form) (input-value input)
      (let ((end (make-other-end :seconds (input-seconds input) :speed speed :form form)))
        (setf (getf (world-other-ends world) port)
              (stable-sort (append (getf (world-other-ends world) port) (list end))
                           #'< :key #'other-end-seconds))))))

(defun wish-for (chip input)
  (let ((world (chip-world chip))
        (wish (list (input-seconds input) (input-target input) (input-value input))))
    (setf (world-wishes world)
          (stable-sort (append (world-wishes world) (list wish)) #'< :key #'first))))

(defun give-input (chip input)
  (let ((seconds (input-seconds input))
        (target (input-target input))
        (value (input-value input)))
    (cond ((string= (input-name input) "speed") (change-other-end chip input))
          ((string/= (input-name input) "receive") (wish-for chip input))
          ((eq target :usb) (type-later (find-host chip) seconds value))
          (t (give-octets chip target value seconds)))))

(defun give-inputs (chip inputs)
  "Gives a chip its inputs. The speeds come first, since they say how fast bytes come in."
  (flet ((changes-speed (input)
           (string= (input-name input) "speed")))
    (dolist (input (append (remove-if-not #'changes-speed inputs)
                           (remove-if #'changes-speed inputs)))
      (give-input chip input))))
