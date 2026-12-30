;;;; What stands behind the registers of a unit that the emulator lacks.

(defpackage :served-units
  (:use :cl)
  (:export #:unit #:make-unit #:unit-name #:unit-base #:unit-size #:is-clear #:is-over
           #:refused-access #:refuse #:refuse-place #:is-served #:load-word #:store-word))

(in-package :served-units)

(define-condition refused-access (error)
  ((text :initarg :text :reader read-text))
  (:report (lambda (fault stream)
             (write-string (read-text fault) stream))))

(defstruct unit
  "read takes the place of a register, and write a place and a word. is-clear says whether the unit
holds no secret, and is-over whether the program needs no more answers."
  name
  base
  size
  read
  write
  (is-clear (constantly t))
  (is-over (constantly nil)))

(defun refuse (form &rest things)
  "The program does what the unit does not allow."
  (error 'refused-access :text (apply #'format nil form things)))

(defun refuse-place (name does place)
  (refuse "~A: the program ~A #x~(~X~), which is no register" name does place))

(defun is-served (unit address)
  (< -1 (- address (unit-base unit)) (unit-size unit)))

(defun check-width (unit place size)
  (unless (and (= size 4) (zerop (mod place 4)))
    (refuse "~A: ~D bytes at #x~(~X~), words only" (unit-name unit) size place)))

(defun load-word (unit place size)
  (check-width unit place size)
  (funcall (unit-read unit) place))

(defun store-word (unit place size word)
  (check-width unit place size)
  (funcall (unit-write unit) place word))

(defun is-clear (unit)
  (funcall (unit-is-clear unit)))

(defun is-over (unit)
  (funcall (unit-is-over unit)))

(provide :served-units)
