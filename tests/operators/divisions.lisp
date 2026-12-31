;;;; The program of division, remainder and shifts on every edge value.

(in-package :operators)

(defun list-patterns (integer-type)
  (append (list "0")
          (when (type-is-signed integer-type)
            (list "-1" (format nil "~D..-2" (find-least integer-type))))
          (list (format nil "1..~D" (find-most integer-type)))))

(defun write-case (integer-type pattern)
  (let ((printer (name-printer integer-type)))
    (if (string= pattern "0")
        "        0 -> Show::words(out, \"none\")"
        (format nil "        ~A -> {
            ~A
            Show::~A(out, x % y)
        }"
                pattern
                (if (and (string= pattern "-1") (= (type-bits integer-type) 64))
                    "Show::words(out, \"minus one \")"
                    (format nil "Show::~A(out, x / y)" printer))
                printer))))

(defun write-division-source (integer-type)
  (let ((name (type-name integer-type))
        (printer (name-printer integer-type)))
    (format nil "divide(change out: Stdout, x: ~A, y: ~A) = none {
    when y {
~{~A~^~%~}
    }

    Show::line(out)
}

shift(change out: Stdout, x: ~A, by: u8) = none {
    count: u8 = by & ~D
    Show::~A(out, x << count)
    Show::~A(out, x >> count)
    Show::line(out)
}

"
            name
            name
            (mapcar (lambda (pattern) (write-case integer-type pattern))
                    (list-patterns integer-type))
            name
            (1- (type-bits integer-type))
            printer
            printer)))

(defun write-division-row (integer-type left right)
  (cond ((zerop right) "none")
        ((and (= right -1) (= (type-bits integer-type) 64))
         (format nil "minus one ~D " (find-remainder left right)))
        (t (format nil "~D ~D " (divide-toward-zero left right) (find-remainder left right)))))

(defun write-shift-row (integer-type value places)
  (format nil "~D ~D " (wrap-value (ash value places) integer-type) (ash value (- places))))

(defun list-division-rows (integer-type edges)
  (loop for left in edges
        append (loop for right in edges
                     collect (write-division-row integer-type left right))
        append (loop for places below (type-bits integer-type)
                     collect (write-shift-row integer-type left places))))

(defun write-divisions (programs integer-type)
  (let* ((edges (list-edges integer-type))
         (body (format nil "        for x in values {
            each(values, (y) -> divide(out, x, y))
            each(0..~D, (by) -> shift(out, x, by as u8))
        }
"
                       (1- (type-bits integer-type)))))
    (save-program programs (format nil "divisions_~A" (type-name integer-type))
                  :source (format nil "~A~A"
                                  (write-division-source integer-type)
                                  (write-main (length edges) integer-type body))
                  :arguments edges
                  :rows (list-division-rows integer-type edges))))
