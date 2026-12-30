;;;; Lists of bytes, and the numbers in them.

(in-package :card-tests)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (size &optional (value 0))
  (make-array size :element-type '(unsigned-byte 8) :initial-element value))

(defun read-number (octets place size)
  "Reads a number of SIZE bytes, the low one first."
  (declare (type octets octets) (type fixnum place size))

  (loop for i of-type fixnum below size
        sum (ash (aref octets (+ place i)) (* 8 i))))

(defun write-number (octets place size number)
  "Writes a number into SIZE bytes, the low one first."
  (loop for i below size
        do (setf (aref octets (+ place i)) (ldb (byte 8 (* 8 i)) number))))

(defun join-octets (parts)
  (let ((joined (make-octets (reduce #'+ parts :key #'length)))
        (place 0))
    (dolist (part parts joined)
      (replace joined part :start1 place)
      (incf place (length part)))))

(defun find-difference (one other)
  "Gives the first place where two lists of the same size differ."
  (declare (type octets one other) (optimize speed))

  (loop for i of-type fixnum below (length one)
        unless (= (aref one i) (aref other i)) return i))

(defun is-same-content (one other)
  "Compares two lists of bytes. NIL stands for a file that is not there."
  (and (typep one 'octets)
       (typep other 'octets)
       (= (length one) (length other))
       (not (find-difference one other))))

(defun read-first-bytes (path size)
  (with-open-file (stream (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8))
    (let ((octets (make-octets size)))
      (read-sequence octets stream)

      octets)))
