;;;; Bytes and words of them, as the cells of a flash hold them.

(in-package :journal-power)

(deftype octets ()
  '(simple-array (unsigned-byte 8) (*)))

(defun make-filled (size byte)
  (make-array size :element-type '(unsigned-byte 8) :initial-element byte))

(defun make-leading (size count)
  "Bytes of which the first count have all bits set."
  (let ((made (make-filled size 0)))
    (fill made #xFF :end (min count size))

    made))

(declaim (inline combine-octets))

(defun combine-octets (operation one two)
  (declare (type function operation)
           (type octets one two))
  (let ((made (make-array (length one) :element-type '(unsigned-byte 8))))
    (dotimes (i (length one) made)
      (setf (aref made i) (logand #xFF (funcall operation (aref one i) (aref two i)))))))

(defun and-octets (one two)
  (declare (optimize speed)
           (type octets one two))
  (combine-octets #'logand one two))

(defun clear-octets (one two)
  "The bits of one that two lacks."
  (declare (optimize speed)
           (type octets one two))
  (combine-octets #'logandc2 one two))

(defun or-octets (one two)
  (declare (optimize speed)
           (type octets one two))
  (combine-octets #'logior one two))

(defun is-all (octets byte)
  (every (lambda (held) (= held byte)) octets))

(defun write-over (octets at part)
  "A copy of the bytes with the part at its place."
  (replace (copy-seq octets) part :start1 at))

(defun read-word (octets at)
  "The word of 32 bits that starts at a byte, the lowest byte first."
  (logior (aref octets at)
          (ash (aref octets (+ at 1)) 8)
          (ash (aref octets (+ at 2)) 16)
          (ash (aref octets (+ at 3)) 24)))

(defun read-words (octets at count)
  (loop for i below count
        collect (read-word octets (+ at (* 4 i)))))

(defun write-words (octets at words)
  (loop for word in words
        for place from at by 4
        do (dotimes (i 4)
             (setf (aref octets (+ place i)) (ldb (byte 8 (* 8 i)) word)))))

(defun pack-words (words)
  (let ((made (make-filled (* 4 (length words)) 0)))
    (write-words made 0 words)

    made))
