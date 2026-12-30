;;;; What a board says of itself over USB. A host stops the run when it breaks the rules of USB 2.0,
;;;; of the class of serial ports or of that of network cards.

(defpackage :usb-descriptions
  (:use :cl :octets :core-state)
  (:export #:board #:make-board #:board-is-group #:board-names #:board-card-text
           #:board-product #:board-product-text
           #:check-device #:check-configuration #:check-text #:find-name #:make-data))

(in-package :usb-descriptions)

(defstruct board
  "Is-group tells that the board is more than a serial port. Names holds its texts by their numbers.
Product-text is the number of the one that names the product, and card-text that of the one for its
network card, or 0. Product is the number that the maker gave the product."
  (is-group nil :type boolean)
  (names '() :type list)
  (product 0 :type (unsigned-byte 16))
  (product-text 0 :type (unsigned-byte 8))
  (card-text 0 :type (unsigned-byte 8)))

(defun make-data (&rest values)
  (coerce values 'octets))

(defun find-name (board number)
  (getf (board-names board) number))

(defun is-data (data start &rest values)
  "Whether bytes from a place on have these values."
  (let ((end (+ start (length values))))
    (and (<= end (length data))
         (every #'= (subseq data start end) values))))

(defun check-rule (holds control &rest arguments)
  (unless holds
    (apply #'stop-run control arguments)))

(defun write-data (data)
  (format nil "~(~{~2,'0x~^ ~}~)" (coerce data 'list)))

;;; The device

(defun check-device (board data)
  (check-rule (and data (= (length data) 18) (is-data data 0 #x12 1))
              "the board describes itself in ~A" (if data (write-data data) "nothing"))
  (check-rule (and (or (is-data data 2 0 2) (is-data data 2 #x10 1))
                   (is-data data 7 64)
                   (is-data data 17 1))
              "the board gives a wrong version, packet size or count")
  (check-rule (or (is-data data 4 2 0 0) (is-data data 4 #xEF 2 1))
              "the board is neither a serial port nor a group of interfaces")
  (setf (board-is-group board) (= (aref data 4) #xEF))
  (setf (board-product board) (read-little data 10 2))
  (setf (board-product-text board) (aref data 15)))

;;; The configuration

(defun split-parts (data)
  "The parts of a configuration. The first byte of each is its size."
  (loop with place = 0
        while (< place (length data))
        collect (let* ((size (aref data place))
                       (end (+ place size)))
                  (check-rule (and (>= size 2) (<= end (length data)))
                              "a part of the configuration has a wrong size")
                  (prog1 (subseq data place end)
                    (setf place end)))))

(defun find-parts (parts kind)
  (remove kind parts :key (lambda (part) (aref part 1)) :test-not #'=))

(defun read-field (parts place)
  "The byte at a place of each part."
  (mapcar (lambda (part) (aref part place)) parts))

(defun is-list (parts place &rest wanted)
  "Whether there are as many parts as wanted, each with the bytes of its own from a place on."
  (and (= (length parts) (length wanted))
       (every (lambda (part values) (apply #'is-data part place values)) parts wanted)))

(defun check-head (board data)
  (check-rule (and (is-data data 0 9 2)
                   (= (aref data 4) (if (board-is-group board) 4 2))
                   (logbitp 7 (aref data 7))
                   (<= (aref data 8) 250))
              "the head of the configuration is wrong"))

(defun check-endpoint (part)
  (check-rule (and (= (length part) 7) (logtest (aref part 2) 15))
              "an endpoint is described wrongly"))

(defun check-port (interfaces endpoints functions)
  "The part of a configuration that describes a serial port."
  (check-rule (and (equal (read-field interfaces 5) '(2 10))
                   (equal (read-field interfaces 2) '(0 1)))
              "the two interfaces are not those of a serial port")
  (check-rule (and (equal (read-field interfaces 4) '(1 2))
                   (is-data (first interfaces) 6 2))
              "an interface counts its endpoints wrongly")
  (check-rule (is-list endpoints 2 '(#x81 3 8) '(2 2 64) '(#x82 2 64))
              "the endpoints are not those the test knows")
  (check-rule (and (equal (sort (read-field functions 2) #'<) '(0 1 2 6))
                   (is-data (first (last functions)) 3 0 1))
              "the serial port lacks a part of its description"))

(defun check-card (board groups interfaces endpoints functions)
  "The part of a configuration that describes a network card of the class CDC-NCM."
  (check-rule (is-list groups 0 '(8 #x0B 0 2 2 2 0 0) '(8 #x0B 2 2 2 #x0D 0 0))
              "the interfaces are not grouped as a serial port and a network card")
  (check-rule (is-list interfaces 2 '(2 0 1 2 #x0D 0) '(3 0 0 #x0A 0 1) '(3 1 2 #x0A 0 1))
              "the interfaces are not those of a network card")
  (check-rule (is-list endpoints 2 '(#x83 3 #x10 0) '(#x84 2 #x40 0) '(#x04 2 #x40 0))
              "the endpoints of the network card are not those the test knows")
  (check-rule (and (equal (read-field functions 2) '(0 6 15 26))
                   (equalp (subseq (second functions) 3) #(2 3)))
              "the network card lacks a part of its description")

  (destructuring-bind (ethernet card) (nthcdr 2 functions)
    (check-rule (and (= (length ethernet) 13)
                     (is-data ethernet 8 #xEA 5)
                     (plusp (aref ethernet 3)))
                "the network card describes its frames wrongly")
    (check-rule (and (= (length card) 6) (is-data card 3 0 1))
                "the network card gives a wrong version")
    (setf (board-card-text board) (aref ethernet 3))))

(defun take-first (count items)
  (subseq items 0 (min count (length items))))

(defun check-configuration (board data)
  (check-head board data)

  (let* ((parts (split-parts data))
         (interfaces (find-parts parts 4))
         (endpoints (find-parts parts 5))
         (functions (find-parts parts #x24)))
    (mapc #'check-endpoint endpoints)

    (cond ((board-is-group board)
           (check-card board
                       (find-parts parts 11)
                       (nthcdr 2 interfaces)
                       (nthcdr 3 endpoints)
                       (nthcdr 4 functions))
           (check-port (take-first 2 interfaces)
                       (take-first 3 endpoints)
                       (take-first 4 functions)))
          (t (check-port interfaces endpoints functions)))))

;;; Texts

(defun check-text (board number data)
  "Text 0 is the list of languages. Every other one is kept by its number."
  (check-rule (and data
                   (>= (length data) 2)
                   (= (aref data 1) 3)
                   (= (aref data 0) (length data))
                   (evenp (length data)))
              "text ~D is wrong: ~A" number (if data (write-data data) "nothing"))

  (if (zerop number)
      (check-rule (is-data data 0 4 3 9 4) "the list of languages is wrong")
      (setf (getf (board-names board) number)
            (sb-ext:octets-to-string data :start 2 :external-format :utf-16le))))
