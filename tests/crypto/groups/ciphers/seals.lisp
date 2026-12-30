;;;; GCM and CCM against NIST CAVP, SP 800-38C, Wycheproof and OpenSSL.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../../vectors.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../../json_vectors.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :cipher-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :cipher-seals
  (:use :cl :octets :questions :vectors :json-vectors :seeded-random :cipher-works)
  (:export #:list-gcm #:list-ccm))

(in-package :cipher-seals)

(defstruct sealed
  "A right message with its cipher text and its tag."
  key nonce extra message text tag)

(defun ask-to-seal (name mode sealed)
  (make-question name
                 (mode-seal mode)
                 (list (sealed-key sealed) (sealed-nonce sealed) (sealed-extra sealed)
                       (sealed-message sealed) (vector (length (sealed-tag sealed))))
                 (join-octets (sealed-text sealed) (sealed-tag sealed))))

(defun ask-to-open (name mode sealed)
  (make-question name
                 (mode-open mode)
                 (list (sealed-key sealed) (sealed-nonce sealed) (sealed-extra sealed)
                       (sealed-text sealed) (sealed-tag sealed))
                 (join-octets (sealed-message sealed) *yes*)))

(defun refuse (name mode sealed &key (nonce (sealed-nonce sealed)) (extra (sealed-extra sealed))
                                  (text (sealed-text sealed)) (tag (sealed-tag sealed)) more)
  "One part is another one, and the cipher text comes back as it was. more holds further fields."
  (make-question name
                 (mode-open mode)
                 (list* (sealed-key sealed) nonce extra text tag more)
                 (join-octets text *no*)))

(defun list-damaged (source name mode sealed)
  (flet ((damage (octets)
           (draw-damaged source octets)))
    (append (list (refuse (format nil "~A tag" name) mode sealed
                          :tag (damage (sealed-tag sealed)))
                  (refuse (format nil "~A nonce" name) mode sealed
                          :nonce (damage (sealed-nonce sealed))))
            (when (plusp (length (sealed-text sealed)))
              (list (refuse (format nil "~A text" name) mode sealed
                            :text (damage (sealed-text sealed)))))
            (when (plusp (length (sealed-extra sealed)))
              (list (refuse (format nil "~A extra" name) mode sealed
                            :extra (damage (sealed-extra sealed))))))))

(defun ask-in-every-way (source name mode sealed)
  (list* (ask-to-seal (format nil "~A seal" name) mode sealed)
         (ask-to-open (format nil "~A open" name) mode sealed)
         (list-damaged source name mode sealed)))

(defun read-published (block)
  "The message is nil in a block that must be refused."
  (make-sealed :key (find-octets block "Key")
               :nonce (find-octets block "IV")
               :extra (find-octets block "AAD")
               :message (when (find-field block "PT")
                          (find-octets block "PT"))
               :text (find-octets block "CT")
               :tag (find-octets block "Tag")))

(defun list-file (name maker)
  "maker gives the question for a title and a sealed message."
  (loop for block in (find-nist-blocks (format nil "~A.rsp" name))
        for index from 0
        when (find-field block "Key")
          collect (funcall maker (format nil "~A ~D" name index) (read-published block))))

(defun list-published-gcm ()
  (flet ((seal (title sealed)
           (ask-to-seal title *gcm* sealed))
         (open-or-refuse (title sealed)
           (if (sealed-message sealed)
               (ask-to-open title *gcm* sealed)
               (refuse title *gcm* sealed))))
    (loop for size in '(128 256)
          append (list-file (format nil "gcmEncryptExtIV~D" size) #'seal)
          append (list-file (format nil "gcmDecrypt~D" size) #'open-or-refuse))))

(defun read-test (test)
  (make-sealed :key (find-hex test "key")
               :nonce (find-hex test "iv")
               :extra (find-hex test "aad")
               :message (find-hex test "msg")
               :text (find-hex test "ct")
               :tag (find-hex test "tag")))

(defun fits-library (group sealed nonce-sizes tag-sizes)
  (let ((tag-size (length (sealed-tag sealed))))
    (and (member (length (sealed-key sealed)) '(16 32))
         (member (length (sealed-nonce sealed)) nonce-sizes)
         (member tag-size tag-sizes)
         (= (find-member group "tagSize") (* 8 tag-size)))))

(defun list-wycheproof-seals (file mode nonce-sizes tag-sizes)
  (loop for (group test) in (list-wycheproof file)
        for sealed = (read-test test)
        for title = (format nil "~A ~D" file (find-member test "tcId"))
        when (fits-library group sealed nonce-sizes tag-sizes)
          append (if (string= (find-member test "result") "valid")
                     (list (ask-to-seal (format nil "~A seal" title) mode sealed)
                           (ask-to-open (format nil "~A open" title) mode sealed))
                     (list (refuse (format nil "~A refuse" title) mode sealed)))))

(defun draw-message (source key-size nonce-size size extra-sizes)
  "A message with no cipher text yet."
  (let ((key (draw-bytes source key-size))
        (nonce (draw-bytes source nonce-size))
        (message (draw-bytes source size)))
    (make-sealed :key key :nonce nonce :message message
                 :extra (draw-bytes source (choose source extra-sizes)))))

(defun seal-drawn (mode drawn tag-size)
  "A copy with the cipher text and the tag."
  (let ((sealed (copy-sealed drawn)))
    (setf (values (sealed-text sealed) (sealed-tag sealed))
          (seal-with-mode mode (sealed-key drawn) (sealed-message drawn)
                          :nonce (sealed-nonce drawn)
                          :extra (sealed-extra drawn)
                          :tag-size tag-size))

    sealed))

(defun list-drawn-gcm-of (source key-size size)
  "One message under both sizes of a tag, and each tag under the other size."
  (loop with drawn = (draw-message source key-size 12 size '(0 1 13 16 20 32 47))
        for tag-size in '(12 16)
        for sealed = (seal-drawn *gcm* drawn tag-size)
        for name = (format nil "GCM key ~D length ~D tag ~D" key-size size tag-size)
        append (ask-in-every-way source name *gcm* sealed)
        collect (refuse (format nil "~A under the other size" name) *gcm* sealed
                        :more (list (vector (- 28 tag-size))))))

(defun list-gcm (source)
  (append (list-published-gcm)
          (list-wycheproof-seals "aes_gcm_test.json" *gcm* '(12) '(12 16))
          (loop for size below 81
                append (loop for key-size in '(16 32)
                             append (list-drawn-gcm-of source key-size size)))))

(defparameter *example-seals*
  '(("1" 7 8 4 "7162015b4dac255d")
    ("3" 12 20 24 "e3b201a9f5b71a7a9b1ceaeccd97e70b6176aad9a4428aa5484392fbc1b09951"))
  "Examples of SP 800-38C: the sizes of the nonce, the extra part and the message, and the end.")

(defun list-published-ccm ()
  (loop for (number nonce-size extra-size size digits) in *example-seals*
        for whole = (parse-hex digits)
        collect (ask-to-seal (format nil "SP 800-38C ~A" number)
                             *ccm*
                             (make-sealed :key (make-range 16 #x40)
                                          :nonce (make-range nonce-size #x10)
                                          :extra (make-range extra-size)
                                          :message (make-range size #x20)
                                          :text (subseq whole 0 size)
                                          :tag (subseq whole size)))))

(defun list-drawn-ccm-of (source size)
  "Every size of a tag with a nonce of another size."
  (loop for tag-size in '(4 8 16)
        for index from 0
        for nonce-size = (+ 7 (mod (+ size index) 7))
        append (loop for key-size in '(16 32)
                     for drawn = (draw-message source key-size nonce-size size
                                               '(0 1 13 14 15 30 47))
                     for name = (format nil "CCM key ~D nonce ~D length ~D tag ~D"
                                        key-size nonce-size size tag-size)
                     append (ask-in-every-way source name *ccm*
                                              (seal-drawn *ccm* drawn tag-size)))))

(defun list-long-ccm (source)
  "Extra parts around the place where their size takes more bytes, and a long message."
  (loop for (extra-size size) in '((#xFEFF 20) (#xFF00 20) (#xFFFF 0) (5 #xFFF0))
        for key = (draw-bytes source 16)
        for nonce = (draw-bytes source 13)
        for extra = (draw-bytes source extra-size)
        for drawn = (make-sealed :key key :nonce nonce :extra extra
                                 :message (draw-bytes source size))
        collect (ask-to-seal (format nil "CCM extra ~D length ~D" extra-size size)
                             *ccm* (seal-drawn *ccm* drawn 8))))

(defun list-ccm (source)
  (append (list-published-ccm)
          (list-wycheproof-seals "aes_ccm_test.json" *ccm* '(7 8 9 10 11 12 13) '(4 8 16))
          (loop for size below 81
                append (list-drawn-ccm-of source size))
          (list-long-ccm source)))

(provide :cipher-seals)
