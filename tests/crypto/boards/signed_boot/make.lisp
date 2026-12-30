;;;; Writes src/release.ves: an image, its manifest and an LMS signature made by the test signer.

(require :base (merge-pathnames "../../base.lisp" *load-truename*))
(require :signer (merge-pathnames "../../models/signer.lisp" *load-truename*))
(require :boot-manifest (merge-pathnames "../../models/boot_manifest.lisp" *load-truename*))

(defpackage :make-release
  (:use :cl :signer :boot-manifest)
  (:import-from :octets #:octets #:split-octets)
  (:import-from :ves-base #:run-driver #:this-folder #:join-path #:write-text))

(in-package :make-release)

(defparameter *folder* (this-folder))

(defparameter *image*
  (coerce (loop for index below 600
                collect (ldb (byte 8 0) (* index 7)))
          'octets))

(defun write-constant (name bytes)
  "The lines of a public list of bytes in Ves."
  (format nil "    ~A: [u8; ~D] = [~%~
               ~{        ~{0x~2,'0X~^, ~},~%~}    ] $ {~%        public~%    }~%"
          name
          (length bytes)
          (loop for row in (split-octets bytes 8)
                collect (coerce row 'list))))

(defun main ()
  (let ((manifest (make-manifest *image* :entry 64)))
    (write-text (join-path *folder* "src/release.ves")
                (format nil "module Release {~%~{~A~^~%~}}~%"
                        (list (write-constant "image" *image*)
                              (write-constant "manifest" manifest)
                              (write-constant "key" (signer-key *signer*))
                              (write-constant "signature" (sign-message *signer* manifest)))))

    0))

(run-driver #'main
            :about "Writes src/release.ves, a signed image for the test of the boot check.")
