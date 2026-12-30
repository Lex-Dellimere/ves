;;;; What a text stands for as a float, a count of steps or a whole number, in exact fractions.

(in-package :text-expected)

(defparameter *shape* "^([+-]?)(\\d*)(?:\\.(\\d*))?(?:[eE]([+-]?\\d+))?\\z")

(defstruct reading
  is-minus
  size)

(defun find-value (text)
  "The sign and the size of a decimal number, or NIL."
  (let ((found (find-match *shape* text)))
    (when found
      (destructuring-bind (whole sign digits places power) found
        (declare (ignore whole))

        (let* ((places (or places ""))
               (power (- (max -9999 (min 9999 (parse-integer (or power "0"))))
                         (length places)))
               (all (concatenate 'string digits places)))
          (when (plusp (length all))
            (make-reading :is-minus (equal sign "-")
                          :size (* (parse-integer all) (expt 10 power)))))))))

(defun find-float-bits (size bits least top)
  "The bits of the float nearest the size, without a sign, or NIL above the largest."
  (if (zerop size)
      0
      (let* ((estimate (- (integer-length (numerator size))
                          (integer-length (denominator size))))
             (exponent (if (> (expt 2 estimate) size) (1- estimate) estimate))
             (unit (max (1+ (- exponent bits)) least))
             (amount (round (/ size (expt 2 unit)))))
        (unless (zerop (ash amount (- bits)))
          (setf amount (ash amount -1))
          (incf unit))

        (unless (> (+ unit bits -1) top)
          (+ amount (ash (- unit least) (1- bits)))))))

(defun read-float (text bits least top width)
  (let* ((found (find-value text))
         (raw (and found (find-float-bits (reading-size found) bits least top))))
    (if raw
        (format nil "~X" (logior raw (if (reading-is-minus found) (ash 1 (1- width)) 0)))
        "-")))

(defun read-steps (text scale bits)
  (let ((found (find-value text)))
    (if (not found)
        "-"
        (let ((steps (round (* (reading-size found) (expt 2 scale))))
              (is-minus (reading-is-minus found)))
          (if (> steps (- (expt 2 (1- bits)) (if is-minus 0 1)))
              "-"
              (format nil "~D" (if is-minus (- steps) steps)))))))

(defun read-whole (text base is-signed)
  (let* ((has-sign (and is-signed
                        (plusp (length text))
                        (find (char text 0) "+-")))
         (body (if has-sign (subseq text 1) text))
         (digits (subseq "0123456789abcdef" 0 base)))
    (if (or (string= body "")
            (notevery (lambda (character) (find (char-downcase character) digits)) body))
        "-"
        (let* ((is-minus (and has-sign (char= (char text 0) #\-)))
               (size (parse-integer body :radix base))
               (most (if is-signed
                         (- (expt 2 63) (if is-minus 0 1))
                         (1- (expt 2 64)))))
          (if (> size most)
              "-"
              (format nil "~D" (if is-minus (- size) size)))))))
