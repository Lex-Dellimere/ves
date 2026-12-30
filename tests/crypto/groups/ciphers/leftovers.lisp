;;;; What AES, CMAC, GCM and CCM must not leave in memory.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :aes (merge-pathnames "../../models/aes.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../../models/openssl_ciphers.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../../models/openssl_codes.lisp" *load-truename*))
(require :cipher-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :cipher-leftovers
  (:use :cl :octets :questions :groups :aes :openssl-ciphers :cipher-works)
  (:import-from :openssl-codes #:compute-cmac)
  (:export #:list-cipher-leftovers))

(in-package :cipher-leftovers)

(defparameter *zeros* (make-octets 16))

(defun keep-words (octets)
  "Words of 4 bytes, highest first, as a little-endian processor keeps them."
  (join-list (mapcar #'reverse (split-octets octets 4))))

(defun keep-numbers (numbers)
  (join-list (loop for number in numbers
                   collect (write-little number 4))))

(defun list-key-parts (key)
  (let ((words (expand-key key)))
    (list (cons "key" key)
          (cons "round keys" (keep-words (join-list words)))
          (cons "sliced keys" (keep-numbers (slice-round-keys words))))))

(defun list-tag-parts (tag)
  (list (cons "right tag" tag)
        (cons "right tag in words" (keep-words tag))))

(defun list-key-leftovers (key name pair)
  (let ((parts (list-key-parts key))
        (zero (cons "zero block" (keep-words (encrypt-blocks key *zeros*)))))
    (cons (make-leftover (format nil "AES block pair, ~A" name)
                         (make-probe +encrypt-blocks+ key pair)
                         (append parts (list (cons "blocks" (keep-words pair)))))
          (loop for title in '("GCM" "CCM" "CMAC")
                for number from 1
                collect (make-leftover (format nil "~A key made, ~A" title name)
                                       (make-probe +make-key+ key (vector number))
                                       (append parts (list zero)))))))

(defun double-block (block)
  "Section 6.1 of SP 800-38B."
  (let* ((doubled (ash (read-big block) 1))
         (cut (ldb (byte 128 0) doubled)))
    (write-big (if (logbitp 128 doubled) (logxor cut #x87) cut) 16)))

(defun list-code-parts (key message)
  (let* ((zero (encrypt-blocks key *zeros*))
         (subkey (double-block zero)))
    (append (list-key-parts key)
            (loop for (name block) in `(("zero block" ,zero)
                                        ("first subkey" ,subkey)
                                        ("second subkey" ,(double-block subkey))
                                        ("first total"
                                         ,(encrypt-blocks key (subseq message 0 16))))
                  collect (cons name (keep-words block))))))

(defun find-begun-code (key message)
  "The total after 20 bytes, with the last four not encrypted yet."
  (let ((rest (join-octets (subseq message 16 20) (make-octets 12))))
    (keep-words (xor-octets (encrypt-blocks key (subseq message 0 16)) rest))))

(defun list-code-leftovers (key name message)
  (let ((parts (list-code-parts key message)))
    (list (make-leftover (format nil "CMAC, ~A" name) (make-probe +make-code+ key message) parts)
          (make-leftover (format nil "CMAC of nothing, ~A" name)
                         (make-probe +make-code+ key #()) parts)
          (make-leftover (format nil "CMAC dropped, ~A" name)
                         (make-probe +make-key+ key #(4) (subseq message 0 20))
                         (append (list-key-parts key)
                                 (list (cons "code so far" (find-begun-code key message))))
                         "drop_code")
          (make-leftover (format nil "CMAC refuse, ~A" name)
                         (make-probe +check-code+ key message (make-octets 4 (char-code #\t)))
                         (append parts (list-tag-parts (compute-cmac key message)))))))

(defun make-counters (mode)
  "The first eight counter blocks for the nonce of a mode. The first one masks the tag."
  (join-list (loop for number below 8
                   collect (if (eq mode *gcm*)
                               (join-octets (mode-nonce mode) (write-big (1+ number) 4))
                               (join-octets #(1) (mode-nonce mode) (write-big number 2))))))

(defun list-stream-parts (mode key)
  "The parts that every run has, and the mask, which GCM needs only for a tag."
  (let* ((stream (encrypt-blocks key (make-counters mode)))
         (mask (cons "mask" (keep-words (subseq stream 0 16))))
         (key-stream (cons "key stream" (keep-words (subseq stream 16))))
         (hash-key (cons "hash key" (keep-words (encrypt-blocks key *zeros*)))))
    (values (append (list-key-parts key)
                    (if (eq mode *gcm*)
                        (list hash-key key-stream)
                        (list mask key-stream)))
            (when (eq mode *gcm*)
              (list mask))
            (subseq stream 16))))

(defun list-seal-leftovers (mode key name message)
  (multiple-value-bind (hidden mask stream) (list-stream-parts mode key)
    (let* ((parts (append hidden mask))
           (size (mode-tag-size mode))
           (wrong-tag (make-octets size (char-code #\t)))
           (right-tag (nth-value 1 (seal-with-mode mode key (xor-octets stream message)))))
      (flet ((make (title work extra text last hidden)
               (make-leftover (format nil "~A ~A, ~A" (mode-title mode) title name)
                              (make-probe work key (mode-nonce mode) extra text last)
                              hidden)))
        (multiple-value-bind (sealed tag) (seal-with-mode mode key message)
          (list (make "seal" (mode-seal mode) *extra* message (vector size) parts)
                (make "seal of nothing" (mode-seal mode) #() #() (vector size) hidden)
                (make "refuse of nothing" (mode-open mode) #() #() wrong-tag parts)
                (make "open" (mode-open mode) *extra* sealed tag parts)
                (make "refuse" (mode-open mode) *extra* message wrong-tag
                  (append parts (list-tag-parts right-tag)))))))))

(defun list-cipher-leftovers (mark)
  (loop with message = (funcall mark 100 6)
        with pair = (funcall mark 32 7)
        for size in '(16 32)
        for key = (funcall mark size 5)
        for name = (format nil "key ~D" size)
        append (list-key-leftovers key name pair)
        append (list-code-leftovers key name message)
        append (list-seal-leftovers *gcm* key name message)
        append (list-seal-leftovers *ccm* key name message)))

(provide :cipher-leftovers)
