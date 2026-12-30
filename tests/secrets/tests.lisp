;;;; The table of the tests that look for secrets.

(defpackage :secret-tests
  (:use :cl :crash-record :interrupt-sweep :next-program :full-ring :secret-refusals
        :secret-walk :secret-memory :timing-bit :residue :nested-secrets :ending-secrets
        :secret-paths :secret-buffers)
  (:export #:list-test-names #:find-test))

(in-package :secret-tests)

(defparameter *tests*
  '(("residue" . test-residue)
    ("record" . test-record)
    ("sweep" . test-sweep)
    ("sweep_virt" . test-sweep-on-virt)
    ("sweep_virt_64" . test-sweep-on-virt-64)
    ("jump" . test-jump)
    ("jump_virt" . test-jump-on-virt)
    ("ring" . test-ring)
    ("refused" . test-refused)
    ("walk" . test-walk)
    ("ways_out" . test-ways-out)
    ("opened" . test-opened)
    ("raw" . test-raw)
    ("remains" . test-remains)
    ("timing_bit" . test-timing-bit)
    ("nested" . test-nested)
    ("raw_nested" . test-raw-nested)
    ("ends" . test-ends)
    ("secret_paths" . test-secret-paths)
    ("found_leaks" . test-found-leaks)
    ("buffers" . test-buffers))
  "Each test gets the compiler. It gives how much it looked at and a text for each find.")

(defun list-test-names ()
  (mapcar #'car *tests*))

(defun find-test (name)
  (or (cdr (assoc name *tests* :test #'string=))
      (error "there is no test ~a. The tests are~{ ~a~}" name (list-test-names))))
