;;;; OSCORE keys, nonces and covered data against RFC 8613 Appendix C and a small model.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :cbor (merge-pathnames "../models/cbor.lisp" *load-truename*))
(require :window (merge-pathnames "../models/window.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../models/openssl_codes.lisp" *load-truename*))

(defpackage :oscore-group
  (:use :cl :octets :questions :groups :cbor :window :seeded-random
        :openssl-ciphers :openssl-codes))

(in-package :oscore-group)

(defconstant +derive+ 1)
(defconstant +exchange+ 2)
(defconstant +arrive-new+ 3)
(defconstant +arrive-restarted+ 4)
(defconstant +run-out+ 5)

(defconstant +aes-ccm+ 10
  "The number of AES-CCM-16-64-128 in the registry of COSE.")

(defconstant +key-size+ 16)
(defconstant +nonce-size+ 13)

(defparameter *nothing* (make-octets 0))

(defparameter *secret* (make-range 16 1))

(defparameter *salt* (parse-hex "9e7ca92223786340"))

(defparameter *group* (parse-hex "37cbf3210017a2d3"))

(defparameter *server* (octets 1))

(defparameter *asked* (parse-hex "01b3747631"))

(defparameter *replied* (join-octets #(#x45 #xFF) (encode-text "Hello World!")))

(defstruct context
  "What both sides of an exchange share. group may be empty."
  secret salt group)

(defparameter *published-keys*
  `(("C.1 client" ,*salt* "" ,*nothing* "f0910ed7295e6ad4b54fc793154302ff"
                  "4622d4dd6d944168eefb54987c" "4622d4dd6d944168eefb54987c")
    ("C.1 server" ,*salt* "01" ,*nothing* "ffb14e093c94c9cac9471648b4f98710"
                  "4622d4dd6d944168eefb54987c" "4722d4dd6d944169eefb54987c")
    ("C.2 client" ,*nothing* "00" ,*nothing* "321b26943253c7ffb6003b0b64d74041"
                  "be35ae297d2dace910c52e99f9" "bf35ae297d2dace910c52e99f9")
    ("C.2 server" ,*nothing* "01" ,*nothing* "e57b5635815177cd679ab4bcec9d7dda"
                  "be35ae297d2dace910c52e99f9" "bf35ae297d2dace810c52e99f9")
    ("C.3 client" ,*salt* "" ,*group* "af2a1300a5e95788b356336eeecd2b92"
                  "2ca58fb85ff1b81c0b7181b85e" "2ca58fb85ff1b81c0b7181b85e")
    ("C.3 server" ,*salt* "01" ,*group* "e39a0c7c77b43f03b4b39ab9a268699f"
                  "2ca58fb85ff1b81c0b7181b85e" "2da58fb85ff1b81d0b7181b85e"))
  "The title, salt, name and group, then the key, the common part of the nonces and nonce 0.")

(defparameter *published-exchanges*
  `(("C.4, C.7, C.8" ,*salt* "" ,*nothing* "612f1092f1776f1c1668b3825e"
                     "dbaad1e9a7e7b2a813d3c31524378303cdafae119106"
                     "4d4c13669384b67354b2b6175ff4b8658c666a6cf88e")
    ("C.5" ,*nothing* "00" ,*nothing* "4ed339a5a379b0b8bc731fffb0" "" "")
    ("C.6" ,*salt* "" ,*group* "72cd7273fd331ac45cffbe55c3" "" ""))
  "The title, salt, name and group, then the sealed request and two sealed replies.")

(defun derive-root (context)
  (extract-root "SHA256" (context-secret context) (context-salt context)))

(defun expand-part (context name label size)
  "RFC 8613, section 3.2.1."
  (let* ((group (context-group context))
         (named-group (if (plusp (length group)) group :null))
         (info (encode-value `(:list ,name ,named-group ,+aes-ccm+ ,label ,size))))
    (expand-root "SHA256" (derive-root context) info size)))

(defun derive-sender-key (context name)
  (expand-part context name "Key" +key-size+))

(defun derive-common-part (context)
  (expand-part context *nothing* "IV" +nonce-size+))

(defun make-nonce (context name number)
  "Section 5.2."
  (let ((padding (make-octets (- 7 (length name)))))
    (xor-octets (derive-common-part context)
                (join-octets (vector (length name)) padding name (write-big number 5)))))

(defun write-shortest (number)
  (write-big number (max 1 (ceiling (integer-length number) 8))))

(defun encode-covered (name number)
  "Section 5.4, inside the structure of COSE that a tag covers."
  (let ((inner (encode-value `(:list 1 (:list ,+aes-ccm+) ,name ,(write-shortest number)
                                     ,*nothing*))))
    (encode-value `(:list "Encrypt0" ,*nothing* ,inner))))

(defun derive-all (context name number)
  (join-octets (derive-sender-key context name)
               (derive-common-part context)
               (make-nonce context name number)
               (encode-covered name number)))

(defun list-context-fields (context name)
  (list (context-secret context) (context-salt context) name (context-group context)))

(defun check-start (title start octets)
  (unless (eql (search start octets) 0)
    (error "the model differs from RFC 8613 ~A" title)))

(defun list-published-keys ()
  (loop for (title salt name group key common nonce) in *published-keys*
        for context = (make-context :secret *secret* :salt salt :group group)
        for sender = (parse-hex name)
        for wanted = (derive-all context sender 0)
        do (check-start title (parse-hex (concatenate 'string key common nonce)) wanted)
        collect (make-question (format nil "RFC 8613 ~A" title) +derive+
                               (append (list-context-fields context sender) (list #(0)))
                               wanted)))

(defun check-covered ()
  "The covered data of C.4 and C.5."
  (loop for (name wanted) in '(("" "8368456e63727970743040488501810a40411440")
                               ("00" "8368456e63727970743040498501810a4100411440"))
        do (check-start "C.4, C.5" (parse-hex wanted) (encode-covered (parse-hex name) 20))))

(defun list-drawn-keys (source)
  (loop for index below 200
        for drawn = (draw-below source (expt 2 40))
        for number = (choose source (list 0 1 255 256 (1- (expt 2 40)) drawn))
        for secret = (draw-bytes source (choose source '(16 32)))
        for salt = (draw-bytes source (draw-below source 9))
        for name = (draw-bytes source (draw-below source 8))
        for group = (draw-bytes source (draw-below source 17))
        for context = (make-context :secret secret :salt salt :group group)
        collect (make-question (format nil "OSCORE ~D" index) +derive+
                               (append (list-context-fields context name)
                                       (list (write-big number 5)))
                               (derive-all context name number))))

(defun seal-part (context names numbers message)
  "names are those of the sender, of the nonce and of the asker, numbers of the nonce and request."
  (destructuring-bind (sender maker asker) names
    (destructuring-bind (nonce-number request-number) numbers
      (seal-message "AES-128-CCM"
                    (derive-sender-key context sender)
                    (make-nonce context maker nonce-number)
                    (encode-covered asker request-number)
                    message
                    8))))

(defun exchange-messages (context name number)
  "A request, a reply under its nonce, a second reply under a nonce of the server, and a repeat."
  (let ((both (list number number)))
    (join-octets #(1)
                 (seal-part context (list name name name) both *asked*)
                 *asked*
                 (seal-part context (list *server* name name) both *replied*)
                 #(1)
                 *replied*
                 (seal-part context (list *server* *server* name) (list 0 number) *replied*)
                 #(0 1)
                 *replied*
                 #(0))))

(defun check-exchange (title wanted request replies)
  (check-start title (parse-hex request) (subseq wanted 1))

  (unless (every (lambda (reply) (search (parse-hex reply) wanted)) replies)
    (error "the model differs from RFC 8613 ~A" title)))

(defun list-published-exchanges ()
  (loop for (title salt name group request . replies) in *published-exchanges*
        for context = (make-context :secret *secret* :salt salt :group group)
        for asker = (parse-hex name)
        for wanted = (exchange-messages context asker 20)
        do (check-exchange title wanted request replies)
        collect (make-question (format nil "RFC 8613 ~A" title) +exchange+
                               (append (list-context-fields context asker) (list #(20) *asked*))
                               wanted)))

(defun list-drawn-exchanges (source)
  (loop for index below 60
        for drawn-name = (draw-bytes source 7)
        for name = (choose source (list *nothing* (octets 0) drawn-name (octets 1 1)))
        for secret = (draw-bytes source 16)
        for salt = (draw-bytes source 8)
        for group = (draw-bytes source (* 8 (mod index 3)))
        for context = (make-context :secret secret :salt salt :group group)
        for drawn = (draw-below source (expt 2 40))
        for number = (choose source (list 0 255 256 (1- (expt 2 40)) drawn))
        collect (make-question (format nil "OSCORE exchange ~D" index) +exchange+
                               (append (list-context-fields context name)
                                       (list (write-big number 5) *asked*))
                               (exchange-messages context name number))))

(defun list-refused-exchanges ()
  (let ((last-numbers (write-big (- (expt 2 40) 2) 5)))
    (list (make-question "OSCORE, one name for both" +exchange+
                         (list *secret* *salt* *server* *nothing* #(5) *asked*)
                         #(0))
          (make-question "OSCORE, numbers run out" +run-out+
                         (list *secret* *salt* *nothing* *nothing* last-numbers)
                         #(1 1 0 0)))))

(defconstant +refused+ 0)
(defconstant +opened+ 1)
(defconstant +opened-new+ 2)

(defstruct server
  "window is nil after a restart, until a request proves that it is new."
  window)

(defun judge-request (server kind number)
  "kind is 0 for a plain request, 1 for a damaged one and 2 for one that proves to be new."
  (let ((window (server-window server)))
    (cond ((= kind 1) +refused+)
          (window (if (take-number window number) +opened-new+ +refused+))
          ((= kind 2)
           (setf (server-window server) (start-window-at number))
           +opened-new+)
          (t +opened+))))

(defun list-arrivals (source)
  (loop for index below 80
        for is-new = (evenp index)
        for server = (make-server :window (and is-new (make-window)))
        for base = (choose source (list 0 300 (- (expt 2 40) 150)))
        for events = (loop repeat 30
                           for number = (+ base (draw-below source 100))
                           collect (cons (choose source '(0 0 0 0 1 2)) number))
        for sent = (loop for (kind . number) in events
                         collect (vector kind)
                         collect (write-big number 5))
        for answers = (loop for (kind . number) in events
                            collect (judge-request server kind number))
        collect (make-question (format nil "OSCORE arrivals ~D" index)
                               (if is-new +arrive-new+ +arrive-restarted+)
                               (list *secret* *salt* *nothing* *nothing* (join-list sent))
                               (coerce answers 'octets))))

(defun list-questions ()
  (check-covered)

  (let ((source (make-chance 7)))
    (append (list-published-keys)
            (list-drawn-keys (make-chance 6))
            (list-published-exchanges)
            (list-drawn-exchanges source)
            (list-refused-exchanges)
            (list-arrivals source))))

(defun probe-keys (secret)
  (make-probe +derive+ secret *salt* *server* *group* #(5)))

(defun list-secrets ()
  (list (make-secret "OSCORE keys" (lambda (filling) (probe-keys (make-filling 16 filling))))
        (make-secret "OSCORE exchange"
                     (lambda (filling)
                       (make-probe +exchange+ (make-filling 16 filling) *salt* *nothing* *group*
                                   #(5) (make-filling 5 filling))))))

(defun list-leftovers (mark)
  (let* ((secret (funcall mark 16 6))
         (context (make-context :secret secret :salt *salt* :group *group*)))
    (list (make-leftover "OSCORE keys" (probe-keys secret)
                         `(("master secret" . ,secret) ("root" . ,(derive-root context)))))))

(add-group (make-group "oscore"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers))
