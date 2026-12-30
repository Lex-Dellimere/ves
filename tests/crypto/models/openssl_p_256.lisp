;;;; Points of P-256 from OpenSSL.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :libcrypto (merge-pathnames "libcrypto.lisp" *load-truename*))

(defpackage :openssl-p-256
  (:use :cl :sb-alien :octets :libcrypto)
  (:export #:find-p-256-key #:agree-p-256))

(in-package :openssl-p-256)

(defconstant +curve-number+ 415)
(defconstant +uncompressed+ 4)
(defconstant +number-size+ 32)
(defconstant +point-size+ 65)

(define-alien-routine ("EC_GROUP_new_by_curve_name" make-curve) system-area-pointer
  (number int))

(define-alien-routine ("EC_GROUP_free" free-curve) void
  (curve system-area-pointer))

(define-alien-routine ("EC_POINT_new" make-point) system-area-pointer
  (curve system-area-pointer))

(define-alien-routine ("EC_POINT_free" free-point) void
  (point system-area-pointer))

(define-alien-routine ("BN_bin2bn" make-number) system-area-pointer
  (octets system-area-pointer)
  (size int)
  (number system-area-pointer))

(define-alien-routine ("BN_free" free-number) void
  (number system-area-pointer))

(define-alien-routine ("EC_POINT_mul" multiply-point) int
  (curve system-area-pointer)
  (product system-area-pointer)
  (base-factor system-area-pointer)
  (point system-area-pointer)
  (point-factor system-area-pointer)
  (numbers system-area-pointer))

(define-alien-routine ("EC_POINT_oct2point" read-point) int
  (curve system-area-pointer)
  (point system-area-pointer)
  (octets system-area-pointer)
  (size size-t)
  (numbers system-area-pointer))

(define-alien-routine ("EC_POINT_point2oct" write-point) size-t
  (curve system-area-pointer)
  (point system-area-pointer)
  (form int)
  (octets system-area-pointer)
  (size size-t)
  (numbers system-area-pointer))

(defun call-with-scalar (scalar function)
  "Calls the function with a whole number in the form of OpenSSL."
  (with-pointers ((start (write-big scalar +number-size+)))
    (with-released (number (make-number start +number-size+ (null-pointer)) free-number)
      (funcall function number))))

(defun write-coordinates (curve point)
  (let ((octets (make-octets +point-size+)))
    (with-pointers ((start octets))
      (write-point curve point +uncompressed+ start +point-size+ (null-pointer)))

    octets))

(defun multiply-on-curve (scalar given)
  "The product of a scalar with the base point, or with a point that 65 bytes give."
  (with-released (curve (make-curve +curve-number+) free-curve)
    (with-released (product (make-point curve) free-point)
      (call-with-scalar
       scalar
       (lambda (factor)
         (if given
             (with-pointers ((start given))
               (check-answer (read-point curve product start (length given) (null-pointer))
                             "EC_POINT_oct2point")
               (check-answer (multiply-point curve product (null-pointer) product factor
                                             (null-pointer))
                             "EC_POINT_mul"))
             (check-answer (multiply-point curve product factor (null-pointer) (null-pointer)
                                           (null-pointer))
                           "EC_POINT_mul"))
         (write-coordinates curve product))))))

(defun find-p-256-key (scalar)
  "The public key of a scalar as 65 bytes, a 4 and both coordinates."
  (multiply-on-curve scalar nil))

(defun agree-p-256 (scalar public)
  "The shared secret of ECDH, which is the first coordinate."
  (subseq (multiply-on-curve scalar public) 1 (1+ +number-size+)))

(provide :openssl-p-256)
