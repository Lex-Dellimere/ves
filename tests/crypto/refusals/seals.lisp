;;;; Nonces, sizes and answers of the ciphers that a program gets wrong.

(require :misuses (merge-pathnames "misuses.lisp" *load-truename*))

(defpackage :seal-misuses
  (:use :cl :misuses)
  (:export #:list-seal-misuses))

(in-package :seal-misuses)

(defstruct cipher
  "The line that makes a key, and the sizes of a nonce and of a tag."
  name maker nonce-size tag-size)

(defparameter *ciphers*
  (loop for (name maker nonce-size tag-size)
          in '(("CCM" "CCM::make_key(bytes)" 13 8)
               ("GCM" "GCM::make_key(bytes, 16)" 12 16)
               ("AsconAEAD128" "AsconAEAD128::make_key(bytes)" 16 16))
        collect (make-cipher :name name :maker maker :nonce-size nonce-size
                             :tag-size tag-size)))

(defun find-cipher (name)
  (find name *ciphers* :key #'cipher-name :test #'string=))

(defun list-sealing (name &key (nonce-size (cipher-nonce-size (find-cipher name))) (times 1)
                            (called name) (size 5) (work "seal"))
  "The lines that seal a message under a key of the cipher with that name."
  (append (list (write-secret-bytes 16)
                (format nil "var message: secret [u8; ~D] = ~A" size (write-zeros size))
                (format nil "number: [u8; ~D] = map(0..~D, (_) -> 1)" nonce-size (1- nonce-size))
                (format nil "key = ~A" (cipher-maker (find-cipher name)))
                "nonce = Nonces::make_from_protocol(number)")
          (loop repeat times
                collect (format nil "_ = ~A::~A(key, nonce, \"\", message)" called work))))

(defun list-nonce-misuses ()
  (append (loop for name in (mapcar #'cipher-name *ciphers*)
                collect (make-misuse (format nil "a nonce is used twice in ~A" name)
                                     *moved*
                                     (list-sealing name)
                                     (list-sealing name :times 2)))
          (loop for (name size code) in `(("CCM" 6 ,*broken*)
                                          ("CCM" 14 ,*other-type*)
                                          ("GCM" 13 ,*other-type*)
                                          ("AsconAEAD128" 12 ,*other-type*))
                collect (make-misuse (format nil "a nonce of ~D bytes goes to ~A" size name)
                                     code
                                     (list-sealing name)
                                     (list-sealing name :nonce-size size)))
          (list (make-misuse "a key of GCM goes to CCM"
                             *other-type*
                             (list-sealing "GCM")
                             (list-sealing "GCM" :called "CCM")))))

(defun list-long-messages ()
  "Sizes that pass the field for the size of a message, SP 800-38C section A.1."
  (loop for work in '("seal" "seal_with_8_byte_tag" "seal_with_4_byte_tag")
        append (loop for (nonce-size size) in `((13 ,(expt 2 16)) (12 ,(expt 2 24)))
                     collect (flet ((seal (size)
                                      (list-sealing "CCM" :nonce-size nonce-size :size size
                                                          :work work)))
                               (make-misuse (format nil "CCM::~A gets ~D bytes with a nonce of ~D"
                                                    work size nonce-size)
                                            *broken*
                                            (seal 100)
                                            (seal size))))))

(defun list-key-making (maker size)
  (let ((module (subseq maker 0 (position #\: maker))))
    (list (write-secret-bytes size)
          (format nil "~A::forget(~A)" module maker))))

(defun list-opening (name result &key (tag-size (cipher-tag-size (find-cipher name)))
                                   (nonce-size (cipher-nonce-size (find-cipher name))))
  "The lines that open a seal. result stands in front of the call."
  (let ((parameters (cond ((string= name "CCM") (format nil "<~D, ~D>" nonce-size tag-size))
                          ((string= name "GCM") (format nil "<~D>" tag-size))
                          (t ""))))
    (list (write-secret-bytes 16)
          "var message: secret [u8; 5] = [1, 2, 3, 4, 5]"
          (format nil "key = ~A" (cipher-maker (find-cipher name)))
          (format nil "seal: ~A::Seal~A = ~A::Seal {" name parameters name)
          (format nil "    nonce = ~A," (write-zeros nonce-size))
          (format nil "    tag = ~A," (write-zeros tag-size))
          "}"
          (format nil "~A~A::open(key, seal, \"\", message)" result name))))

(defun list-key-sizes ()
  (append (loop for maker in '("CCM::make_key(bytes)" "GCM::make_key(bytes, 16)"
                               "CMAC::make_key(bytes, 16)")
                collect (make-misuse (format nil "~A gets 24 bytes" maker)
                                     *broken*
                                     (list-key-making maker 32)
                                     (list-key-making maker 24)))
          (loop for (name code right wrong)
                  in `(("a GCM key is for tags of 8 bytes" ,*broken*
                        "GCM::make_key(bytes, 12)" "GCM::make_key(bytes, 8)")
                       ("a CMAC key is for tags of 2 bytes" ,*no-proof*
                        "CMAC::make_key(bytes, 3)" "CMAC::make_key(bytes, 2)"))
                collect (make-misuse name code
                                     (list-key-making right 16)
                                     (list-key-making wrong 16)))))

(defun list-opening-sizes ()
  (append (loop for size in '(1 3 6 12)
                collect (make-misuse (format nil "CCM opens a tag of ~D bytes" size)
                                     *broken*
                                     (list-opening "CCM" "_ = " :tag-size 4)
                                     (list-opening "CCM" "_ = " :tag-size size)))
          (loop for (size code) in `((6 ,*broken*) (14 ,*other-type*))
                collect (make-misuse (format nil "CCM opens with a nonce of ~D bytes" size)
                                     code
                                     (list-opening "CCM" "_ = ")
                                     (list-opening "CCM" "_ = " :nonce-size size)))))

(defun list-customization (size)
  (list (format nil "long: [u8; ~D] = ~A" size (write-zeros size))
        "AsconXOF128::forget_message(AsconCXOF128::start(long))"))

(defun list-ignored-answers ()
  (append (loop for name in (mapcar #'cipher-name *ciphers*)
                collect (make-misuse (format nil "the answer of ~A::open is ignored" name)
                                     *unused*
                                     (list-opening name "_ = ")
                                     (list-opening name "")))
          (let ((setup (list (write-secret-bytes 16) "key = CMAC::make_key(bytes, 4)"))
                (check "CMAC::check_tag(key, \"text\", \"code\")"))
            (list (make-misuse "the answer of CMAC::check_tag is ignored"
                               *unused*
                               (append setup (list (format nil "_ = ~A" check)))
                               (append setup (list check)))))))

(defun list-seal-misuses ()
  (append (list-nonce-misuses)
          (list-long-messages)
          (list-key-sizes)
          (list-opening-sizes)
          (list (make-misuse "Ascon is customized with 257 bytes"
                             *broken*
                             (list-customization 256)
                             (list-customization 257)))
          (list-ignored-answers)))

(provide :seal-misuses)
