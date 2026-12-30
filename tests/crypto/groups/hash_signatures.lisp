;;;; LMS and HSS against RFC 8554, RFC 9858, NIST ACVP and signatures made by a model.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../json_vectors.lisp" *load-truename*))
(require :lms (merge-pathnames "../models/lms.lisp" *load-truename*))

(defpackage :hash-signatures-group
  (:use :cl :octets :questions :groups :json-vectors :lms))

(in-package :hash-signatures-group)

(defconstant +verify+ 1)
(defconstant +verify-parts+ 2)
(defconstant +verify-chain+ 3)
(defconstant +verify-chain-parts+ 4)
(defconstant +drop+ 5)

(defconstant +last-number+ (1- (expt 2 32)))

(defparameter *shake-set* "RFC 9858 A.3"
  "A test over SHAKE256, which the library refuses.")

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun write-number (number)
  (write-big number 4))

(defun drop-first-number (octets)
  (subseq octets 4))

(defun is-one-tree (test)
  "Whether an HSS key has one level, so that an LMS key stands inside it."
  (let ((key (find-member test "key")))
    (and (>= (length key) 8) (string= (subseq key 0 8) "00000001"))))

(defun ask-about-test (test)
  (let* ((name (find-member test "name"))
         (key (find-hex test "key"))
         (message (find-hex test "message"))
         (signature (find-hex test "signature"))
         (is-right (and (find-member test "valid") (string/= name *shake-set*)))
         (wanted (if is-right *yes* *no*)))
    (flet ((ask (work)
             (make-question name work (list key message signature) wanted)))
      (if (string= (find-member test "form") "LMS")
          (list (ask +verify+) (ask +verify-parts+))
          (cons (ask +verify-chain+)
                (when (is-one-tree test)
                  (list (make-question (format nil "~A as LMS" name)
                                       +verify+
                                       (list (drop-first-number key) message
                                             (drop-first-number signature))
                                       wanted))))))))

(defun list-published ()
  (loop for test across (read-document "post_quantum/lms.json")
        append (ask-about-test test)))

(defun ask-for-tree (name message tree seed wanted)
  "A signature of the model under one tree."
  (multiple-value-bind (key signature) (sign-message message tree seed)
    (make-question name +verify+ (list key message signature) wanted)))

(defun list-every-set ()
  "Trees with many leaves take narrow chains only in the model, since wide ones cost too much."
  (let ((message (encode-text "a message for every set")))
    (append (loop for (size width) in '((32 1) (32 2) (32 4) (32 8) (24 1) (24 2) (24 4) (24 8))
                  append (loop for height in (if (= width 8) '(5 25) '(5 10 15 20 25))
                               for sizes = (format nil "~D ~D ~D" size width height)
                               collect (ask-for-tree (format nil "LMS ~A" sizes) message
                                                     (make-tree size width height) sizes *yes*)))
            (loop for leaf in (list 0 1 (1- (expt 2 25)))
                  collect (ask-for-tree (format nil "LMS leaf ~D" leaf) message
                                        (make-tree 24 4 25 :leaf leaf) "leaf" *yes*)))))

(defun damage (octets place)
  (flip-bit octets (+ (* 8 place) (mod place 8))))

(defun list-damaged (name kind octets places maker)
  "maker gives the fields for a list of bytes with one bit changed."
  (loop for place in places
        collect (make-question (format nil "~A ~A byte ~D" name kind place)
                               +verify+ (funcall maker (damage octets place)) *no*)))

(defun list-places (first size step)
  (loop for place from first below size by step
        collect place))

(defun list-changes-of-set (message size width step key-step)
  "One bit changed at every so many bytes of the signature, the key and the message."
  (let ((name (format nil "LMS ~D ~D" size width)))
    (multiple-value-bind (key signature) (sign-message message (make-tree size width 5) name)
      (let ((places (append (list 0 3 4 7)
                            (list-places 8 (length signature) step)
                            (list (1- (length signature))))))
        (append (list (make-question name +verify+ (list key message signature) *yes*))
                (list-damaged name "signature" signature places
                              (lambda (bad) (list key message bad)))
                (list-damaged name "key" key (list-places 0 (length key) key-step)
                              (lambda (bad) (list bad message signature)))
                (list-damaged name "message" message (list-places 0 (length message) key-step)
                              (lambda (bad) (list key bad signature))))))))

(defun list-other-messages (message)
  "The message without its last byte, with one more, and none at all."
  (multiple-value-bind (key signature) (sign-message message (make-tree 32 8 5) "LMS 32 8")
    (loop for bad in (list (octets)
                           (subseq message 0 (1- (length message)))
                           (join-octets message #(0)))
          collect (make-question (format nil "LMS 32 8 message of ~D" (length bad))
                                 +verify+ (list key bad signature) *no*))))

(defun list-changes ()
  "Width 2 takes the fewest hashes, so it has the most changes. A check of a set with 32 bytes and
width 8 costs 4300 hashes."
  (let ((message (encode-text "a message that is changed")))
    (append (loop for (size width step key-step) in '((24 2 11 1) (24 4 43 5) (32 8 251 19))
                  append (list-changes-of-set message size width step key-step))
            (list-other-messages message))))

(defun list-other-signatures (name size fields)
  "The signature cut at the ends of its parts, and with more behind it."
  (destructuring-bind (key message signature) fields
    (let ((whole (length signature)))
      (append (loop for count in (list 0 1 3 4 7 8 (+ 8 size) (- whole size) (1- whole))
                    collect (make-question (format nil "~A signature of ~D" name count)
                                           +verify+
                                           (list key message (subseq signature 0 count))
                                           *no*))
              (loop for more in (list (octets 0) (make-octets size) signature)
                    collect (make-question (format nil "~A signature and ~D" name (length more))
                                           +verify+
                                           (list key message (join-octets signature more))
                                           *no*))))))

(defun list-other-keys (name fields)
  (destructuring-bind (key message signature) fields
    (let ((whole (length key)))
      (append (loop for count in (list 0 1 7 8 23 24 (- whole 8) (1- whole))
                    collect (make-question (format nil "~A key of ~D" name count)
                                           +verify+
                                           (list (subseq key 0 count) message signature)
                                           *no*))
              (loop for more in (list (octets 0) (make-octets 8))
                    collect (make-question (format nil "~A key and ~D" name (length more))
                                           +verify+
                                           (list (join-octets key more) message signature)
                                           *no*))))))

(defun list-lengths ()
  (loop with message = (encode-text "lengths")
        for (size width) in '((24 8) (24 4) (32 4))
        for name = (format nil "LMS ~D ~D" size width)
        for (key signature) = (multiple-value-list
                               (sign-message message (make-tree size width 5) "lengths"))
        for fields = (list key message signature)
        append (list-other-signatures name size fields)
        append (list-other-keys name fields)))

(defun list-mixed-sizes (message size other)
  "One time keys of one size under a tree of the other."
  (multiple-value-bind (key signature) (sign-message message (make-tree size 4 5) "mixed")
    (let ((other-type (write-number (find-tree-type other 5))))
      (list (make-question (format nil "LMS mixed ~D ~D" size other)
                           +verify+
                           (list (join-octets other-type (drop-first-number key))
                                 message signature)
                           *no*)
            (ask-for-tree (format nil "LMS signed ~D ~D" size other)
                          message (make-tree size 4 5 :node-size other) "mixed" *no*)))))

(defun list-mixed-sets ()
  "Mixed sizes, and leaves outside their tree."
  (let ((message (encode-text "mixed")))
    (append (list-mixed-sizes message 24 32)
            (list-mixed-sizes message 32 24)
            (loop for leaf in (list 32 33 64 (expt 2 31) +last-number+)
                  collect (ask-for-tree (format nil "LMS leaf ~D of 32" leaf) message
                                        (make-tree 24 4 5 :leaf leaf) "outside" *no*)))))

(defun make-small-tree ()
  (make-tree 24 4 5))

(defun make-large-tree ()
  (make-tree 32 4 10))

(defun list-wrong-levels (name fields level-count)
  "Another count of levels in front of the key or of the signature."
  (destructuring-bind (key message signature) fields
    (loop for levels in (list 0 (1- level-count) (1+ level-count) 9 +last-number+)
          for start = (write-number levels)
          collect (make-question (format nil "~A key of ~D levels" name levels)
                                 +verify-chain+
                                 (list (join-octets start (drop-first-number key))
                                       message signature)
                                 *no*)
          unless (= levels (1- level-count))
            collect (make-question (format nil "~A signature of ~D keys" name levels)
                                   +verify-chain+
                                   (list key message
                                         (join-octets start (drop-first-number signature)))
                                   *no*))))

(defun ask-for-chain (message sizes trees)
  "sizes names the trees, the top one first."
  (let ((name (format nil "HSS ~{~A~^ ~}" sizes)))
    (multiple-value-bind (key signature) (make-chain message trees name)
      (let ((fields (list key message signature)))
        (list* (make-question name +verify-chain+ fields *yes*)
               (make-question (format nil "~A in parts" name) +verify-chain-parts+ fields *yes*)
               (list-wrong-levels name fields (length trees)))))))

(defun list-right-chains (message)
  (loop with small = "24/4/5"
        with large = "32/4/10"
        for sizes in (list (list small)
                           (list large small)
                           (list small large)
                           (list small small small)
                           (loop repeat 8
                                 collect small))
        for trees = (loop for size in sizes
                          collect (if (string= size small) (make-small-tree) (make-large-tree)))
        append (ask-for-chain message sizes trees)))

(defun list-chain-changes (message)
  "Three trees with one bit changed or with the end cut off."
  (multiple-value-bind (key signature)
      (make-chain message (list (make-small-tree) (make-large-tree) (make-small-tree)) "changed")
    (let ((size (length signature)))
      (append (loop for place in (append (list 0 1 2 3) (list-places 4 size 149) (list (1- size)))
                    collect (make-question (format nil "HSS signature byte ~D" place)
                                           +verify-chain+
                                           (list key message (damage signature place))
                                           *no*))
              (loop for count in (append (list 0 3 4 5) (list-places 900 size 531)
                                         (list (1- size)))
                    collect (make-question (format nil "HSS signature of ~D" count)
                                           +verify-chain+
                                           (list key message (subseq signature 0 count))
                                           *no*))
              (list (make-question "HSS signature and 1"
                                   +verify-chain+
                                   (list key message (join-octets signature #(0)))
                                   *no*)
                    (make-question "HSS message"
                                   +verify-chain+
                                   (list key (join-octets message (encode-text ".")) signature)
                                   *no*))))))

(defun list-levels-over-one (message)
  "One tree whose key and signature claim to stand under more or fewer levels."
  (multiple-value-bind (key signature) (sign-message message (make-small-tree) "alone")
    (loop for (levels wanted) in `((1 ,*yes*) (2 ,*no*) (0 ,*no*))
          for key-count = (ldb (byte 32 0) (1- levels))
          collect (make-question (format nil "HSS ~D levels over one signature" levels)
                                 +verify-chain+
                                 (list (join-octets (write-number levels) key)
                                       message
                                       (join-octets (write-number key-count) signature))
                                 wanted))))

(defun ask-for-unknown-type (message)
  (flet ((change-type (octets)
           (join-octets (subseq octets 0 4) (write-number 9) (subseq octets 8))))
    (multiple-value-bind (key signature) (sign-message message (make-tree 32 1 5) "unknown")
      (make-question "LMS one time keys of type 9"
                     +verify+
                     (list (change-type key) message (change-type signature))
                     *no*))))

(defun list-chains ()
  (let ((message (encode-text "a message under a chain of trees"))
        (nine-trees (loop repeat 9
                          collect (make-large-tree))))
    (multiple-value-bind (key signature) (make-chain message nine-trees "nine")
      (append (list-right-chains message)
              (list (make-question "HSS nine levels"
                                   +verify-chain+ (list key message signature) *no*))
              (list-chain-changes message)
              (list-levels-over-one message)
              (list (ask-for-unknown-type message)
                    (ask-for-drop message))))))

(defun ask-for-drop (message)
  (multiple-value-bind (key signature) (sign-message message (make-small-tree) "dropped")
    (make-question "LMS dropped" +drop+ (list key message signature) *yes*)))

(defun list-questions ()
  (append (list-published)
          (list-every-set)
          (list-changes)
          (list-lengths)
          (list-mixed-sets)
          (list-chains)))

(add-group (make-group "hash_signatures" :list-questions #'list-questions))
