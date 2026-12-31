;;;; Writes the programs of every integer type.

(in-package :operators)

(defun write-operator-programs (folder)
  (dolist (integer-type *integer-types*)
    (write-pairs folder integer-type)
    (write-divisions folder integer-type)
    (write-constants folder integer-type)))
