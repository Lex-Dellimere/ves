;;;; The CRC-32 of a file, which ves version names as its build.

(in-package :run-commands)

(defun divide-by-polynomial (byte)
  (let ((rest byte))
    (dotimes (bit 8 rest)
      (setf rest (if (oddp rest)
                     (logxor #xEDB88320 (ash rest -1))
                     (ash rest -1))))))

(defun compute-checksum (bytes)
  (let ((table (coerce (loop for byte below 256
                             collect (divide-by-polynomial byte))
                       'vector))
        (rest #xFFFFFFFF))
    (loop for byte across bytes
          do (setf rest (logxor (aref table (logand (logxor rest byte) #xFF))
                                (ash rest -8))))

    (logxor rest #xFFFFFFFF)))
