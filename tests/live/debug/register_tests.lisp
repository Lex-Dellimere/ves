;;;; Registers of devices. The debugger never reads one that a read changes.

(defpackage :register-tests
  (:use :cl :ves-base :ves-base/json :checks :dialog :live-debugger :made-projects :service))

(in-package :register-tests)

(defparameter *settings* "0x02010055 { is_on = true, mode = Fast, level = 5, count = 513 }")
(defparameter *whole-meter* (format nil "Meter { settings = ~A, limit = 70000 }" *settings*))
(defparameter *left-alone* "this register is left alone, since a read changes it")
(defparameter *write-only* "this register can only be written")

(defun check-registers (board)
  (let ((text (read-source "registers")))
    (with-dialog (dialog "registers" text :board board)
      (say dialog "stop ~D when meter.settings.mode == Fast" (find-line text "turns = turns"))
      (check-says dialog "go" "turns = turns +% 1")
      (check-says dialog "names" "gauge: Meter = 0x")
      (check-says dialog "show gauge.settings"
                  (format nil "gauge.settings: Settings = ~A" *settings*))
      (check-says dialog "show meter.settings"
                  (format nil "meter.settings: Settings = ~A" *settings*))
      (check-says dialog "show gauge" *whole-meter*)
      (check-says dialog "show gauge.settings.count" "gauge.settings.count: u16 = 513")

      (check-says dialog "show link"
                  (format nil "Port { begin = write only, is_ready = false, ~
                               data = left alone, is_full = left alone }"))
      (check-says dialog "show link.data" *left-alone*)
      (check-says dialog "show link.is_full" *left-alone*)
      (check-says dialog "show link.begin" *write-only*)
      (end-dialog dialog))))

(defun test-dialog-shows-registers ()
  (check-registers "QemuVirt"))

(defun test-dialog-shows-registers-of-64-bits ()
  (check-registers "QemuVirt64"))

;;; A register that a function takes

(defun make-given-program ()
  (join-texts (list (read-source "registers"
                                 "is_on: bool at bit 0" "is_on: bool at bit 0 read write"
                                 "turns = turns +% 1" "turns = turns +% look(gauge.settings)")
                    (read-source "look"))))

(defun check-given-register (board)
  (with-dialog (dialog "given" (make-given-program) :board board)
    (say dialog "stop look")
    (check-says dialog "go" "when settings.is_on")
    (check-says dialog "names" "settings: Settings = 0x")
    (check-says dialog "show settings" (format nil "settings: Settings = ~A" *settings*))
    (check-says dialog "show settings.mode" "settings.mode: Mode = Fast")
    (end-dialog dialog)))

(defun test-dialog-shows-a-register-given-to-a-function ()
  (check-given-register "QemuVirt"))

(defun test-dialog-shows-a-register-of-64-bits-given-to-a-function ()
  (check-given-register "QemuVirt64"))

;;; Serial ports of the library

(defun check-serial-port (dialog text changed shown write-only)
  "Changed is the field that the program sets, and shown what its register then shows."
  (say dialog "stop ~D" (find-line text "turns = turns"))
  (check-says dialog "go" "turns = turns +% 1")
  (check-says dialog "names" "port: ")
  (check-says dialog (format nil "show port.~A" changed) "bool = true")
  (check-says dialog
              (format nil "show port.~A" (first (split-text changed ".")))
              shown)
  (check-says dialog "show port.data" *left-alone*)
  (check-says dialog (format nil "show port.~A" write-only) *write-only*)
  (check-says dialog "show port" "data = left alone, outgoing = write only, " shown)
  (end-dialog dialog))

(defparameter *feather-port-with-pins* "
joined: USART = usart1 $ {
    pins pa9, pa10
}
")

(defun test-dialog-shows-a-serial-port ()
  (let ((text (join-texts (list (read-source "serial"
                                             "DEVICE = PLACE" "USART = joined"
                                             "CHANGED" "control.parity")
                                *feather-port-with-pins*))))
    (with-dialog (dialog "serial" text :board "FeatherF405")
      (check-serial-port dialog text "control.parity" "0x00000400 { " "baud"))))

(defparameter *port-with-pins* "
joined: UART = uart1 $ {
    pins gp8, gp9
}
")

(defun pico-test-shows-a-serial-port (board)
  (let ((text (join-texts (list (read-source "serial"
                                             "DEVICE = PLACE" "UART = joined"
                                             "CHANGED" "form.parity")
                                *port-with-pins*))))
    (with-pico-dialog (dialog "serial" text board)
      (check-serial-port dialog text "form.parity" "0x00000002 { " "outgoing"))))

;;; In ves live

(defun list-fields (service value)
  (read-field (ask service "read" "handle" (read-field value "handle")) "values"))

(defun check-gauge (service gauge)
  (check-that "the device shows its address" (starts-with "0x" (read-field gauge "text")))
  (check-same "how many fields it has" (read-field gauge "parts") 2)

  (let ((fields (list-fields service gauge)))
    (check-same "the settings" (read-shown fields "settings") *settings*)
    (check-same "how many fields they have"
                (read-field (find-named fields "settings") "parts")
                4)
    (check-same "the limit" (read-shown fields "limit") "70000")))

(defun check-link (service link)
  (let ((fields (list-fields service link)))
    (check-parts (read-field (find-named fields "data") "missing") "left alone")
    (check-parts (read-field (find-named fields "begin") "missing") "only be written")))

(defun find-missing (fields)
  "The names of the fields that are left out, each with the reason."
  (loop for field across fields
        when (find-json field "missing")
          collect (list (read-field field "name") (find-json field "missing"))))

(defun test-live-gives-the-fields-of-one-register ()
  (let ((text (read-source "registers")))
    (with-service (service)
      (build-kept service "registers" text :board "QemuVirt")
      (set-stops service (find-line text "turns = turns"))
      (ask service "run")
      (await-pause service "line")

      (let ((fields (list-fields service (read-value service "meter.settings"))))
        (check-same "the names" (read-fields fields "name") '("is_on" "mode" "level" "count"))
        (check-same "the values" (read-fields fields "text") '("true" "Fast" "5" "513")))

      (check-same "what a read would change"
                  (find-missing (list-fields service (read-value service "port")))
                  `(("begin" ,*write-only*)
                    ("data" ,*left-alone*)
                    ("is_full" ,*left-alone*))))))

(defun test-live-shows-registers ()
  (let ((text (read-source "registers")))
    (with-service (service)
      (build-kept service "registers" text :board "QemuVirt")
      (set-stops service (find-line text "turns = turns"))
      (ask service "run")
      (await-pause service "line")

      (let ((values (read-field (ask service "frames") "frames" 0 "values")))
        (check-gauge service (find-named values "gauge"))
        (check-link service (find-named values "link")))

      (check-same "the whole device" (read-field (read-value service "meter") "text") *whole-meter*)
      (check-parts (read-field (ask-refused service "read" "name" "port.data") "message")
                   "left alone")

      (let ((watch (start-watch service "meter.settings" "rate" 30)))
        (set-stops service)
        (ask service "continue")
        (await-watched service watch
                       (lambda (value)
                         (equal (read-field value "text") *settings*)))))))
