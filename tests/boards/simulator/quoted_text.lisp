;;;; Bytes as a text in quotes, as the lines of a trace hold them.

(defpackage :quoted-text
  (:use :cl :octets)
  (:export #:quote-octets #:read-quoted #:is-text))

(in-package :quoted-text)

(defparameter *escapes* '((0 . #\0) (9 . #\t) (10 . #\n) (13 . #\r) (34 . #\") (92 . #\\)))

(defun write-octet (octet stream)
  (let ((escape (cdr (assoc octet *escapes*))))
    (cond (escape (format stream "\\~C" escape))
          ((<= 32 octet 126) (write-char (code-char octet) stream))
          (t (format stream "\\x~(~2,'0x~)" octet)))))

(defun quote-octets (data)
  (with-output-to-string (stream)
    (write-char #\" stream)

    (loop for octet across data
          do (write-octet octet stream))

    (write-char #\" stream)))

(defun is-text (data)
  "Whether bytes hold only letters, tabs and the ends of lines."
  (every (lambda (octet)
           (or (member octet '(9 10 13 27))
               (<= 32 octet 126)
               (>= octet 128)))
         data))

(defun read-escape (stream)
  "The byte that the letters behind a backslash name, or NIL."
  (let ((letter (read-char stream nil)))
    (if (eql letter #\x)
        (let ((high (digit-char-p (read-char stream nil #\?) 16))
              (low (digit-char-p (read-char stream nil #\?) 16)))
          (and high low
               (+ (* 16 high) low)))
        (car (rassoc letter *escapes*)))))

(defun append-letter (output letter)
  (append-octets output (sb-ext:string-to-octets (string letter) :external-format :utf-8)))

(defun is-in-quotes (text)
  (and (>= (length text) 2)
       (char= (char text 0) #\")
       (char= (char text (1- (length text))) #\")))

(defun read-quoted (text)
  "The bytes of a text in quotes, or NIL when it is no such text."
  (when (is-in-quotes text)
    (with-input-from-string (stream text :start 1 :end (1- (length text)))
      (loop with output = (make-output)
            for letter = (read-char stream nil)
            while letter
            do (case letter
                 (#\" (return nil))
                 (#\\ (append-octet output (or (read-escape stream) (return nil))))
                 (t (append-letter output letter)))
            finally (return (coerce output 'octets))))))
