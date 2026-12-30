;;;; Loads OpenSSL's libcrypto and holds what every caller of it needs.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :libcrypto
  (:use :cl :sb-alien :octets)
  (:export #:null-pointer #:is-null #:check-answer #:check-pointer #:with-pointers
           #:with-released))

(in-package :libcrypto)

(load-shared-object "libcrypto.so.3")

(defun null-pointer ()
  (sb-sys:int-sap 0))

(defun is-null (pointer)
  (zerop (sb-sys:sap-int pointer)))

(defun check-answer (answer name)
  (unless (= answer 1)
    (error "~A answered ~D" name answer)))

(defun check-pointer (pointer name)
  (when (is-null pointer)
    (error "~A gave nothing" name))

  pointer)

(defmacro with-pointers (bindings &body body)
  "Binds each name to the address of a list of bytes, which stays in its place meanwhile."
  (let ((kept (loop for (name) in bindings
                    collect (gensym (symbol-name name)))))
    `(let ,(loop for (nil octets) in bindings
                 for name in kept
                 collect `(,name (coerce ,octets 'octets)))
       (sb-sys:with-pinned-objects ,kept
         (let ,(loop for (pointer) in bindings
                     for name in kept
                     collect `(,pointer (sb-sys:vector-sap ,name)))
           ,@body)))))

(defmacro with-released ((name maker release) &body body)
  "Binds a thing of OpenSSL and gives it back at the end."
  `(let ((,name (check-pointer ,maker ,(string-downcase name))))
     (unwind-protect (progn ,@body)
       (,release ,name))))

(provide :libcrypto)
