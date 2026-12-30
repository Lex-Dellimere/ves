;;;; A private copy of the compiler and its library in which the clock of Linux stands still.

(defpackage :late-kit
  (:use :cl :ves-base)
  (:import-from :late-model #:*first-time*)
  (:export #:prepare-compiler))

(in-package :late-kit)

(defparameter *library-folders* '("core" "stdlib" "targets" "chips" "boards"))

(defparameter *moment* "    moment_low: atomic u32 = ~d
    moment_high: atomic u32 = ~d

")

(defparameter *time-now* "    time_now() = u64 {
        high: u64 = Atomic::read(moment_high)
        (high << 32) | Atomic::read(moment_low)
    } $ {
        public
    }
")

(defparameter *wait-until* "    wait_until(time: u64) = none {
        when time > time_now() {
            true -> {
                _ = Atomic::swap(moment_low, wrap(time, u32))
                _ = Atomic::swap(moment_high, wrap(time >> 32, u32))
            }
            false -> none
        }
    } $ {
        public
    }
")

(defun find-place (part text start)
  (or (search part text :start2 start)
      (error "the library of Linux has no ~s" part)))

(defun replace-function (text head new)
  "Puts the new text in the place of the function with this head, up to the end of its claims."
  (let* ((start (find-place (format nil "    ~a" head) text 0))
         (claims (find-place (format nil "    } $ {~%") text start))
         (closing (format nil "    }~%"))
         (end (+ (find-place closing text claims) (length closing))))
    (concatenate 'string (subseq text 0 start) new (subseq text end))))

(defun add-moment (text)
  (let* ((head (format nil "module Linux {~%"))
         (inside (+ (find-place head text 0) (length head)))
         (moment (format nil *moment*
                         (mod *first-time* (ash 1 32))
                         (floor *first-time* (ash 1 32)))))
    (concatenate 'string (subseq text 0 inside) moment (subseq text inside))))

(defun stop-clock (path)
  (let* ((text (read-text path))
         (with-time (replace-function text "time_now() = u64 {" *time-now*))
         (with-wait (replace-function with-time "wait_until(time: u64) = none {" *wait-until*)))
    (write-text path (add-moment with-wait))))

(defun prepare-compiler (compiler folder)
  "Copies the compiler and its library into the folder and gives the path of the copy."
  (let* ((kit (join-path folder "late_kit"))
         (tree (folder-of (folder-of (real-path compiler))))
         (own-compiler (join-path kit "build" "ves")))
    (copy-file compiler own-compiler)

    (dolist (name *library-folders*)
      (copy-folder (join-path tree name) (join-path kit name)))

    (stop-clock (join-path kit "targets" "Linux" "linux.ves"))

    own-compiler))
