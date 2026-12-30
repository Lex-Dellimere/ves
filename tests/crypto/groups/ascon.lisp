;;;; The Ascon functions of SP 800-232 against the files of the Ascon team and NIST, and a model.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../vectors.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../json_vectors.lisp" *load-truename*))
(require :ascon (merge-pathnames "../models/ascon.lisp" *load-truename*))
(require :kept-states (merge-pathnames "../models/kept_states.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))

(defpackage :ascon-group
  (:use :cl :octets :questions :groups :vectors :json-vectors :ascon :seeded-random)
  (:import-from :kept-states #:keep-words))

(in-package :ascon-group)

(defconstant +seal+ 1)
(defconstant +open+ 2)
(defconstant +hash+ 3)
(defconstant +hash-by-octets+ 4)
(defconstant +hash-splits+ 5)
(defconstant +hash-again+ 6)
(defconstant +stream+ 8)
(defconstant +stream-by-octets+ 9)
(defconstant +stream-splits+ 10)
(defconstant +stream-reads+ 11)
(defconstant +customized+ 13)

(defconstant +seal-alone+ 50)
(defconstant +open-alone+ 51)
(defconstant +drop-hash+ 52)
(defconstant +keep-hash+ 53)
(defconstant +keep-stream+ 54)
(defconstant +make-key-alone+ 55)

(defparameter *nonce* (encode-text "nonce of 16 byte"))
(defparameter *extra* (encode-text "extra data that is public"))

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun write-size (size)
  (write-little size 2))

(defun seal-whole (key nonce extra message)
  "The cipher text with the tag behind it."
  (multiple-value-bind (sealed tag) (seal key nonce extra message)
    (join-octets sealed tag)))

(defun ask-about-team-seal (block)
  (let* ((name (format nil "Ascon team AEAD ~A" (find-field block "Count")))
         (bit (mod (parse-integer (find-field block "Count")) 128))
         (given (loop for field in '("Key" "Nonce" "AD")
                      collect (find-octets block field)))
         (message (find-octets block "PT"))
         (whole (find-octets block "CT"))
         (sealed (subseq whole 0 (length message)))
         (tag (subseq whole (length message))))
    (list (make-question (format nil "~A seal" name)
                         +seal+ (append given (list message)) whole)
          (make-question (format nil "~A open" name)
                         +open+ (append given (list sealed tag)) (join-octets message *yes*))
          (make-question (format nil "~A refuse" name)
                         +open+
                         (append given (list sealed (flip-bit tag bit)))
                         (join-octets sealed *no*)))))

(defun list-team-seals ()
  (mapcan #'ask-about-team-seal (find-blocks "ascon/LWC_AEAD_KAT_128_128.txt")))

(defun replace-field (fields place field)
  (loop for old in fields
        for index from 0
        collect (if (= index place) field old)))

(defun refuse-fields (name fields)
  "The answer to a wrong tag is the cipher text as it was, and a no."
  (make-question name +open+ fields (join-octets (elt fields 3) *no*)))

(defun list-changed-bits (fields)
  "Every bit of every part changed once."
  (loop for part in '("key" "nonce" "extra" "message" "tag")
        for field in fields
        for place from 0
        append (loop for bit below (* 8 (length field))
                     collect (refuse-fields (format nil "bit ~D of the ~A" bit part)
                                            (replace-field fields place (flip-bit field bit))))))

(defun list-changed-sizes (fields)
  (loop for (place part) in '((2 "extra") (3 "message"))
        for field = (elt fields place)
        append (loop for changed in (list (subseq field 0 (1- (length field)))
                                          (join-octets field #(0))
                                          (join-octets field #(1))
                                          (octets))
                     collect (refuse-fields (format nil "~A of ~D bytes" part (length changed))
                                            (replace-field fields place changed)))))

(defun move-octet (fields)
  "The first byte of the cipher text goes to the end of the extra part."
  (destructuring-bind (key nonce extra sealed tag) fields
    (list key nonce (join-octets extra (subseq sealed 0 1)) (subseq sealed 1) tag)))

(defun draw-fields (source &rest sizes)
  (loop for size in sizes
        collect (draw-bytes source size)))

(defun list-forgeries ()
  "A message that lost or gained bytes, and one with a wrong bit in any part."
  (destructuring-bind (key nonce extra message) (draw-fields (make-chance 232) 16 16 21 37)
    (multiple-value-bind (sealed tag) (seal key nonce extra message)
      (let ((fields (list key nonce extra sealed tag)))
        (append (list (make-question "the right seal" +open+ fields (join-octets message *yes*)))
                (list-changed-bits fields)
                (list-changed-sizes fields)
                (list (refuse-fields "a byte moved to the extra part" (move-octet fields))))))))

(defun list-drawn-seals ()
  (loop for size below 70
        for fields = (draw-fields (make-chance size) 16 16 (mod (* size 7) 70) size)
        for (key nonce extra message) = fields
        for (sealed tag) = (multiple-value-list (apply #'seal fields))
        collect (make-question (format nil "model seal ~D" size)
                               +seal+ fields (join-octets sealed tag))
        collect (make-question (format nil "model open ~D" size)
                               +open+
                               (list key nonce extra sealed tag)
                               (join-octets message *yes*))))

(defun find-masked-nonce (test)
  "NIST masks the nonce with a second key where a test has one."
  (let ((nonce (find-hex test "nonce")))
    (if (find-member test "secondKey")
        (xor-octets nonce (find-hex test "secondKey"))
        nonce)))

(defun ask-about-nist-seal (test)
  "NIST cuts some tags, and the program always gives a whole one."
  (let* ((fields (list (find-hex test "key") (find-masked-nonce test)
                       (find-hex test "ad") (find-hex test "pt")))
         (whole-tag (nth-value 1 (apply #'seal fields)))
         (size (floor (find-member test "tagLen") 8))
         (number (find-member test "tcId")))
    (assert (equalp (subseq whole-tag 0 size) (subseq (find-hex test "tag") 0 size))
            () "the model and NIST differ on ~D" number)

    (make-question (format nil "NIST AEAD ~D" number)
                   +seal+ fields (join-octets (find-hex test "ct") whole-tag))))

(defun ask-about-nist-stream (test)
  "Only the tests of Ascon-CXOF128 have a customization."
  (let* ((is-customized (find-member test "cs"))
         (wanted (find-hex test "md"))
         (fields (list (find-hex test "msg") (write-size (length wanted)))))
    (make-question (format nil "NIST XOF ~D" (find-member test "tcId"))
                   (if is-customized +customized+ +stream+)
                   (if is-customized
                       (append fields (list (find-hex test "cs")))
                       fields)
                   wanted)))

(defun list-nist-tests ()
  (let ((document (read-document "nist/AsconSP800232.json")))
    (append (loop for test across (find-member document "AEAD128")
                  unless (equal (find-member test "reason") "modified tag")
                    collect (ask-about-nist-seal test))
            (loop for test across (find-member document "Hash256")
                  collect (make-question (format nil "NIST hash ~D" (find-member test "tcId"))
                                         +hash+
                                         (list (find-hex test "msg"))
                                         (find-hex test "md")))
            (loop for name in '("XOF128" "CXOF128")
                  append (map 'list #'ask-about-nist-stream (find-member document name))))))

(defun list-team-hashes ()
  (loop for block in (find-blocks "ascon/LWC_HASH_KAT_128_256.txt")
        append (loop for (way work) in `(("whole" ,+hash+) ("bytes" ,+hash-by-octets+))
                     collect (make-question (format nil "Ascon team hash ~A ~A"
                                                    (find-field block "Count") way)
                                            work
                                            (list (find-octets block "Msg"))
                                            (find-octets block "MD")))))

(defun list-team-streams ()
  (loop for block in (find-blocks "ascon/LWC_XOF_KAT_128_512.txt")
        append (loop for (way work) in `(("whole" ,+stream+) ("bytes" ,+stream-by-octets+))
                     collect (make-question (format nil "Ascon team XOF ~A ~A"
                                                    (find-field block "Count") way)
                                            work
                                            (list (find-octets block "Msg") (write-size 64))
                                            (find-octets block "MD")))))

(defun list-team-customized ()
  (loop for block in (find-blocks "ascon/LWC_CXOF_KAT_128_512.txt")
        collect (make-question (format nil "Ascon team CXOF ~A" (find-field block "Count"))
                               +customized+
                               (list (find-octets block "Msg")
                                     (write-size 64)
                                     (find-octets block "Z"))
                               (find-octets block "MD"))))

(defun ask-for-splits (size)
  (let* ((message (draw-bytes (make-chance size) size))
         (digest (compute-hash-256 message)))
    (list (make-question (format nil "hash of ~D, every split" size)
                         +hash-splits+ (list message) digest)
          (make-question (format nil "hash of ~D, used again" size)
                         +hash-again+ (list message) digest)
          (make-question (format nil "XOF of ~D, every split" size)
                         +stream-splits+ (list message) (make-xof-128 message 32))
          (make-question (format nil "XOF gives ~D" size)
                         +stream+ (list message (write-size size)) (make-xof-128 message size)))))

(defun list-customizations ()
  (loop with message = (encode-text "message")
        for size in (append (loop for size below 20
                                  collect size)
                            '(63 64 65 255 256))
        for customization = (draw-bytes (make-chance size) size)
        collect (make-question (format nil "CXOF customization of ~D" size)
                               +customized+
                               (list message (write-size 50) customization)
                               (make-cxof-128 message 50 customization))))

(defun list-splits ()
  (let ((message (encode-text "output")))
    (append (loop for size below 33
                  append (ask-for-splits size))
            (list (make-question "XOF, every split of the output"
                                 +stream-reads+ (list message) (make-xof-128 message 40)))
            (list-customizations))))

(defun list-questions ()
  (append (list-team-seals)
          (list-forgeries)
          (list-drawn-seals)
          (list-nist-tests)
          (list-team-hashes)
          (list-team-streams)
          (list-team-customized)
          (list-splits)))

(defun make-opening (filling)
  "The question that opens a right seal under a secret key."
  (let ((key (make-filling 16 filling)))
    (multiple-value-bind (sealed tag) (seal key *nonce* *extra* (make-filling 100 filling))
      (make-probe +open+ key *nonce* *extra* sealed tag))))

(defun list-seal-secrets ()
  (list (make-secret "Ascon-AEAD128 seal"
                     (lambda (filling)
                       (make-probe +seal+
                                   (make-filling 16 filling) *nonce* *extra*
                                   (make-filling 100 filling))))
        (make-secret "Ascon-AEAD128 refuse"
                     (lambda (filling)
                       (make-probe +open+
                                   (make-filling 16 filling) *nonce* *extra*
                                   (make-octets 100 (char-code #\s))
                                   (make-octets 16 (char-code #\t)))))
        (make-secret "Ascon-AEAD128 open" #'make-opening)))

(defun list-hash-secrets ()
  (loop for (name work . fields) in `(("Ascon-Hash256" ,+hash+)
                                      ("Ascon-XOF128" ,+stream+ ,(write-size 100))
                                      ("Ascon-CXOF128" ,+customized+
                                                       ,(write-size 100) ,(encode-text "purpose")))
        collect (let ((work work)
                      (fields fields))
                  (make-secret name
                               (lambda (filling)
                                 (apply #'make-probe work (make-filling 100 filling) fields))))))

(defun list-secrets ()
  (append (list-seal-secrets)
          (list-hash-secrets)))

(defun list-seal-leftovers (key message)
  (multiple-value-bind (sealed tag) (seal key *nonce* *extra* message)
    (let* ((state (cons "state after the extra part"
                        (keep-words (start-aead key *nonce* *extra*))))
           (secret (cons "key" key))
           (parts (list secret (cons "message" message) state)))
      (list (make-leftover "Ascon-AEAD128 key"
                           (make-probe +make-key-alone+ key) (list secret) "make_key")
            (make-leftover "Ascon-AEAD128 seal"
                           (make-probe +seal-alone+ key *nonce* *extra* message) parts "seal")
            (make-leftover "Ascon-AEAD128 open"
                           (make-probe +open-alone+ key *nonce* *extra* sealed tag)
                           (list secret state)
                           "open")
            (make-leftover "Ascon-AEAD128 refuse"
                           (make-probe +open-alone+ key *nonce* *extra* sealed
                                       (xor-octets tag (make-octets 16 #xFF)))
                           (append parts (list (cons "right tag" tag)))
                           "open")))))

(defun list-state-parts (states)
  "The first state comes before the message and holds nothing secret."
  (loop for state in (rest states)
        for number from 1
        collect (cons (format nil "state ~D" number) (keep-words state))))

(defun list-hash-leftovers (message)
  (multiple-value-bind (states digest) (make-sponge +hash-256+ message 32)
    (let ((first (cons "message" message))
          (parts (list-state-parts states)))
      (list (make-leftover "Ascon-Hash256"
                           (make-probe +keep-hash+ message)
                           (list* first (cons "digest" digest) parts)
                           "hash_256_kept_back")
            (make-leftover "Ascon-Hash256 dropped"
                           (make-probe +drop-hash+ message)
                           (cons first (subseq parts 0 12))
                           "hash_256_dropped")))))

(defun list-stream-leftovers (message)
  (multiple-value-bind (states stream) (make-sponge +xof-128+ message 40)
    (list (make-leftover "Ascon-XOF128"
                         (make-probe +keep-stream+ message)
                         (list* (cons "message" message)
                                (cons "stream" stream)
                                (list-state-parts states))
                         "run_xof_128" "run_xof_128_kept_back"))))

(defun list-leftovers (mark)
  "The works for this end the program at once, so no later call covers what is left."
  (let ((message (funcall mark 100 6)))
    (append (list-seal-leftovers (funcall mark 16 5) message)
            (list-hash-leftovers message)
            (list-stream-leftovers message))))

(defun measure-blocks (name maker)
  (measure-per-octet name maker 64 192))

(defun list-speeds ()
  (let ((zeros (make-octets 16)))
    (list (measure-blocks "Ascon-AEAD128 seal"
                          (lambda (size) (make-probe +seal+ zeros zeros #() (make-octets size))))
          (measure-blocks "Ascon-AEAD128 extra part"
                          (lambda (size) (make-probe +seal+ zeros zeros (make-octets size) #())))
          (measure-blocks "Ascon-AEAD128 open"
                          (lambda (size)
                            (multiple-value-bind (sealed tag)
                                (seal zeros zeros #() (make-octets size))
                              (make-probe +open+ zeros zeros #() sealed tag))))
          (measure-blocks "Ascon-Hash256"
                          (lambda (size) (make-probe +hash+ (make-octets size))))
          (measure-blocks "Ascon-XOF128 stream"
                          (lambda (size)
                            (make-probe +stream+ (encode-text "seed") (write-size size)))))))

(add-group (make-group "ascon"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers
                       :list-speeds #'list-speeds))
