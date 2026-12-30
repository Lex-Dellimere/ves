;;;; Checks of JSON.

(defpackage :ves-base-tests/json
  (:use :cl :ves-base :ves-base-tests :ves-base/json))

(in-package :ves-base-tests/json)

(define-check "a value comes in from a text and from bytes"
  (let ((text "{\"name\": \"ü\", \"list\": [1, 2.5, true, false, null], \"inner\": {\"x\": -3}}"))
    (dolist (source (list text (encode-text text)))
      (let ((value (parse-json source)))
        (demand-equal "ü" (find-json value "name"))
        (demand-equal '(1 2.5d0 t nil null) (coerce (find-json value "list") 'list))
        (demand-equal -3 (find-json value "inner" "x"))
        (demand-equal '(nil t) (multiple-value-list (find-json value "list" 3)))
        (demand-equal '(nil nil) (multiple-value-list (find-json value "list" 5)))
        (demand-equal '(nil nil) (multiple-value-list (find-json value "none" "x")))))))

(define-check "a value goes out in the order given"
  (demand-equal "{\"b\":1,\"a\":[true,false,null,\"x\\\"y\"],\"c\":[]}"
                (print-json (make-json-object "b" 1 "a" (vector t nil 'null "x\"y") "c" #()))))

(define-check "a text that is no JSON is a fault"
  (dolist (text '("{\"a\": }" "[1, 2" "" "{} x"))
    (demand (handler-case (progn
                            (parse-json text)
                            nil)
              (error () t))
            (format nil "~S is a fault" text))))
