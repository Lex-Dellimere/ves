;;;; Signs a program with a test key. Needs SBCL and OpenSSL 3.

(require :signing (merge-pathnames "signing.lisp" *load-truename*))

(defpackage :sign
  (:use :cl :ves-base :signing))

(in-package :sign)

(defun parse-address (text)
  "A whole number, or one in hexadecimal digits after 0x."
  (if (starts-with "0x" text)
      (parse-integer text :start 2 :radix 16)
      (parse-integer text)))

(defun main (&key release security-version words)
  (unless (= (length words) 3)
    (error "sign.lisp takes three words: PROGRAM SLOT SIGNED"))

  (destructuring-bind (program slot signed) words
    (write-bytes signed (sign-image (find-image (read-bytes program))
                                    :slot (parse-address slot)
                                    :release release
                                    :security-version security-version))

    0))

(run-driver #'main
            :about "Signs a program for a slot in flash with a test key."
            :words "PROGRAM SLOT SIGNED: a built image, the address of its slot and the new file"
            :options '(("--release N" :whole 1 "the number of the release")
                       ("--security-version N" :whole 0 "no older one starts after it")))
