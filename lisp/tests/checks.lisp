;;;; What the checks of the base share: their list, comparing, and small drivers made on the spot.

(defpackage :ves-base-tests
  (:use :cl :ves-base)
  (:export #:run-checks #:define-check #:demand #:demand-equal))

(in-package :ves-base-tests)

(defvar *checks* nil
  "Pairs of a name and a function, which ends with a fault when something is wrong.")

(defmacro define-check (name &body body)
  `(push (cons ,name (lambda () ,@body)) *checks*))

(defun is-equal (one two)
  (if (and (vectorp one) (vectorp two) (not (stringp one)))
      (and (= (length one) (length two)) (not (mismatch one two)))
      (equal one two)))

(defun shorten (thing)
  (cut-text (prin1-to-string thing) 300))

(defun demand-equal (wanted got)
  (unless (is-equal wanted got)
    (error "wanted ~A, got ~A" (shorten wanted) (shorten got))))

(defun demand (is-so description)
  (unless is-so
    (error "it does not hold that ~A" description)))

(defun demand-fault (part function)
  "The function has to end with a fault that has the part in its message."
  (let ((message (handler-case (progn
                                 (funcall function)
                                 nil)
                   (error (fault)
                     (princ-to-string fault)))))
    (demand message (format nil "a fault comes with ~S" part))
    (demand (contains part message) (format nil "~S has ~S in it" message part))))

(defun run-shell (script &rest options)
  (apply #'run-program (list "sh" "-c" script) options))

(defun measure-seconds (function)
  (let ((start (get-internal-real-time)))
    (funcall function)

    (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

(defun write-driver (folder forms &key (base (project-path "lisp")))
  "A driver with the forms, as text, behind the lines that load the base. Returns its path."
  (write-text (join-path folder "a driver.lisp")
              (format nil "(load ~S)~%(defpackage :small (:use :cl :ves-base))~%~
                           (in-package :small)~%~A~%"
                      (join-path base "load.lisp")
                      forms)))

(defun list-driver-words (path &rest words)
  (list* "sbcl" "--script" path words))

(defun run-small-driver (forms &rest options)
  "The outcome of a driver with these forms."
  (with-work-folder (folder)
    (apply #'run-program (list-driver-words (write-driver folder forms)) options)))

(defun does-run (process)
  "Whether the process is there and no zombie."
  (let ((path (format nil "/proc/~D/stat" process)))
    (and (is-file path)
         (not (contains ") Z " (decode-text (or (ignore-errors (read-bytes path)) #())))))))

(defun run-checks (&key words jobs)
  (let ((chosen (remove-if-not (lambda (check)
                                 (contains (or (first words) "") (car check)))
                               (reverse *checks*))))
    (report-tally (check-all (lambda (check)
                               (funcall (cdr check))
                               nil)
                             chosen
                             :jobs jobs
                             :name #'car)
                  "checks of the base pass")))
