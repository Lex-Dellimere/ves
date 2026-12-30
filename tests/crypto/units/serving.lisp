;;;; Runs a program in the emulator and answers each access to the registers of a unit.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))
(require :debugger (merge-pathnames "../runs/debugger.lisp" *load-truename*))
(require :accesses (merge-pathnames "accesses.lisp" *load-truename*))
(require :served-units (merge-pathnames "served_units.lisp" *load-truename*))

(defpackage :serving
  (:use :cl :octets :debugger :accesses :served-units)
  (:import-from :ves-base #:with-program #:join-path)
  (:export #:run-with-units #:start-at-port #:read-registers))

(in-package :serving)

(defconstant +counter+ 32
  "The number of the register that holds the place of the next instruction.")

(defconstant +most-seconds+ 60)

(defun start-at-port (words path)
  "The command of an emulator that waits for a debugger at the path."
  (append words (list "-S" "-gdb" (format nil "unix:path=~A,server=on,wait=off" path))))

(defun read-registers (port)
  (mapcar #'read-little (split-octets (parse-octets (ask port "g")) 4)))

(defun go-on (port changes)
  "Changes registers, lets the program run and gives the reason of its next stop."
  (let ((packets (loop for (number . word) in changes
                       collect (format nil "P~(~X~)=~A" number
                                       (print-octets (write-little word 4))))))
    (apply #'send-packets port (append packets (list "c")))

    (dolist (packet packets)
      (unless (equal (receive port) "OK")
        (error "the emulator refuses ~A" packet)))

    (receive port)))

(defun find-code (port codes place)
  "The four bytes of code at a place. They are read once."
  (or (gethash place codes)
      (setf (gethash place codes) (read-memory port place 4))))

(defun find-unit (units address place)
  (or (find-if (lambda (unit) (is-served unit address)) units)
      (refuse "#x~(~X~) at #x~(~X~) is no register of a model" address place)))

(defun cut-word (word size)
  (ldb (byte (* 8 size) 0) word))

(defun serve-access (unit access registers)
  "Gives the registers that change."
  (let ((place (- (access-address access) (unit-base unit)))
        (size (access-size access))
        (register (access-register access)))
    (if (access-is-load access)
        (list (cons register (cut-word (load-word unit place size) size)))
        (progn
          (store-word unit place size (cut-word (elt registers register) size))
          '()))))

(defun answer-access (port units codes)
  "Serves the access that the program stands at, and gives the registers to change."
  (let* ((registers (read-registers port))
         (place (elt registers +counter+))
         (code (find-code port codes place))
         (access (or (read-access code registers)
                     (refuse "~A at #x~(~X~) is no load or store of one register"
                             (print-octets code) place))))
    (cons (cons +counter+ (+ place (access-length access)))
          (serve-access (find-unit units (access-address access) place) access registers))))

(defun watch-unit (port unit)
  (let ((answer (ask port (format nil "Z4,~(~X,~X~)" (unit-base unit) (unit-size unit)))))
    (unless (equal answer "OK")
      (error "no watchpoint at #x~(~X~)" (unit-base unit)))))

(defun is-at-access (answer)
  (and answer (search "watch:" answer)))

(defun has-ended (answer)
  (or (null answer)
      (find (char answer 0) "WX")))

(defun follow-program (port units)
  "Lets the program run to its end, or until a unit is over."
  (loop with codes = (make-hash-table)
        with answer = (go-on port '())
        while (is-at-access answer)
        do (let ((changes (answer-access port units codes)))
             (when (some #'is-over units)
               (return))

             (setf answer (go-on port changes)))
        finally (unless (has-ended answer)
                  (error "the program stopped with ~A" answer))))

(defun run-with-units (words units folder)
  "Starts the emulator with a command. The socket goes into the folder."
  (let ((path (join-path folder "port")))
    (with-program (emulator (start-at-port words path))
      (let ((port (open-port path :seconds +most-seconds+)))
        (unwind-protect
             (progn
               (mapc (lambda (unit) (watch-unit port unit)) units)
               (follow-program port units))
          (close-port port))))))

(provide :serving)
