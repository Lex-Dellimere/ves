;;;; ves value FILE and ves fmt -, which an editor runs without a service.

(defpackage :command-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :text-places :workspace :fixes))

(in-package :command-tests)

(defun run-with-input (input &rest words)
  (run-program (cons (find-compiler) words) :input input :seconds 30))

(defun check-refused (outcome &rest parts)
  "It ends with 1, prints nothing as its output, and the parts stand in what it says."
  (check-same "the exit code" (outcome-code outcome) 1)
  (check-same "the output" (outcome-output outcome) "")
  (apply #'check-parts (outcome-errors outcome) parts))

;;; Values

(defparameter *values*
  (make-json-object
   "theme" "Dark"
   "other" (make-json-object "Custom" #xFFCC00)
   "size" 14
   "name" "Fira \"Code\" 漢"
   "offset" -5
   "large" 18446744073709551615
   "small" -9000000000
   "half" -2.75d0
   "keys" (vector (make-json-object "letter" 97 "with_control" t "level" 0.5d0)
                  (make-json-object "letter" 98 "with_control" nil "level" -1.25d0))
   "pair" (vector 3 t)
   "computed" 29))

(defun run-value (text)
  (let ((path (join-path *work-folder* "settings.ves")))
    (write-text path text)
    (run-ves "value" path)))

(defun test-values-of-a-file ()
  (let ((outcome (run-value (read-source "settings.ves"))))
    (check-same "the exit code" (outcome-code outcome) 0)
    (check-same "the values" (parse-json (outcome-output outcome)) *values*)))

(defun test-value-that-does-not-fit ()
  (check-refused (run-value (list-lines "size: u8 = 300")) "V0501"))

(defun test-values-of-no-file ()
  (check-refused (run-ves "value" (join-path *work-folder* "nothing.ves")) "nothing.ves"))

;;; Layout

(defun test-layout-of-the-input ()
  (let ((outcome (run-with-input (list-lines "a:u8=1" "f( x :u8 )=u8{" "x+1" "}") "fmt" "-")))
    (check-same "what it says" (outcome-errors outcome) "")
    (check-same "the exit code" (outcome-code outcome) 0)
    (check-same "the text"
                (outcome-output outcome)
                (list-lines "a: u8 = 1" "f(x: u8) = u8 -> x + 1"))))

(defun test-layout-of-no-text ()
  (let ((outcome (run-with-input "" "fmt" "-")))
    (check-same "the exit code" (outcome-code outcome) 0)
    (check-same "the text" (outcome-output outcome) "")))

(defun test-mistake-in-the-input ()
  "The file that is named stands in the message."
  (check-refused (run-with-input (list-lines "a: u8 = (1 +") "fmt" "-" "src/main.ves")
                 "at src/main.ves:"))

(defun test-mistake-in-the-input-as-json ()
  (let ((outcome (run-with-input (list-lines "a: u8 = 1" "b: u8 = ] 2") "fmt" "-" "--json")))
    (check-refused outcome)
    (check-same "the place"
                (read-field (parse-json (outcome-errors outcome)) 0 "range")
                (make-range (make-position 1 8) (make-position 1 9)))))
