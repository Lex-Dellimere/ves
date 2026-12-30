;;;; Random layouts, as packets in memory and as devices at an address, against a model of bits.

(defpackage :layouts
  (:use :cl :ves-base/seeded-random :more-random :word-model :layouts-types :layouts-memory)
  (:import-from :routines #:make-program)
  (:import-from :octets #:make-octets)
  (:import-from :ves-base/texts #:replace-text #:split-lines)
  (:export #:*targets* #:write-program))

(in-package :layouts)

(defparameter *targets* #("LinuxX86_64"))

(defparameter *most-faults* 2
  "The restarts that the project of a program allows.")

(defparameter *argument-count* 6)

(defparameter *packet-program*
  "DECLARATIONSshow_bytes(change out: Stdout, bytes: [u8; SIZE]) = none {
    for byte in bytes {
        Show::unsigned(out, byte)
    }

    Show::line(out)
}

reactor Main {
    owns out: Stdout = stdout
    owns given: Arguments = arguments

    on start {
READS        bytes: [u8; SIZE] = [BYTES]
        when NAME::view(bytes) {
            Ok(packet) -> {
                var held: NAME = packet
BODY                Linux::exit(0)
            }
            Bad(_) -> Linux::exit(9)
        }
    }
}
")

(defparameter *device-program* "DECLARATIONStype Room: record {
    bytes: [u8; 4_194_304]
}

held_room: Room $ {
    zeroed
}

device: NAME at 0x0060_0000

show_bytes(change out: Stdout, room: Room) = none {
    first: usize = 0x0060_0000 -% bits(ref room, usize)
    for index in 0..LAST {
        Show::unsigned(out, room.bytes[first +% index])
    }

    Show::line(out)
}

reactor Main {
    owns out: Stdout = stdout
    owns held: NAME = device
    owns room: Room = held_room
    owns given: Arguments = arguments

    on start {
        first: usize = 0x0060_0000 -% bits(ref room, usize)
SETTINGSREADSBODY        Linux::exit(0)
    }
}
")

(defstruct transcript
  "The statements of one program and what they print, the newest first."
  (lines '())
  (output '()))

(defstruct writer
  "What statements are drawn from, and the transcript that they go into."
  source
  layout
  is-device
  arguments
  memory
  (transcript (make-transcript)))

(defun note-line (writer line)
  (push line (transcript-lines (writer-transcript writer))))

(defun note-output (writer text)
  (push text (transcript-output (writer-transcript writer))))

(defun show-field (writer field start path)
  "A statement that prints a field, with the text that it has to print."
  (let ((number (read-field (writer-memory writer) field start))
        (type (field-type field)))
    (cond
      ((string= type "bool")
       (note-line writer (format nil "Show::truth(out, ~a)" path))
       (note-output writer (if (zerop number) "false " "true ")))
      (t
       (let ((printer (if (is-signed type) "number" "unsigned")))
         (note-line writer (format nil "Show::~a(out, ~a)" printer path)))

       (note-output writer (format nil "~d " number))))))

(defun name-path (path field)
  (format nil "~a.~a" path (field-name field)))

(defun find-inner-start (field start)
  (+ start (floor (field-bit field) 8)))

(defun list-plain-fields (fields start path)
  "Each field without a layout in it, as the field, the byte where its layout starts and its path."
  (loop for field in fields
        for own-path = (name-path path field)
        if (field-inner field)
          nconc (list-plain-fields (layout-fields (field-inner field))
                                   (find-inner-start field start)
                                   own-path)
        else
          collect (list field start own-path)))

(defun print-pack-statement (writer)
  (if (writer-is-device writer)
      "show_bytes(out, room)"
      (format nil "show_bytes(out, ~a::pack(held))" (layout-name (writer-layout writer)))))

(defun show-all (writer)
  "Prints every field and then every byte."
  (loop for (field start path) in (list-plain-fields (layout-fields (writer-layout writer))
                                                     0
                                                     "held")
        do (show-field writer field start path))

  (note-line writer "Show::line(out)")
  (note-output writer (string #\Newline))
  (note-line writer (print-pack-statement writer))
  (note-output writer (format nil "~{~d ~}~%" (coerce (writer-memory writer) 'list))))

(defun draw-truth (source name number)
  (let ((place (draw-below source 64)))
    (values (format nil "((~a >> ~d) & 1) == 1" name place)
            (ldb (byte 1 place) number))))

(defun draw-constant (source field)
  (let* ((width (field-width field))
         (number (draw-below source (ash 1 width))))
    (when (is-signed (field-type field))
      (decf number (ash 1 (1- width))))

    (values (format nil "~d" number) number)))

(defun mask-argument (name type width number)
  (values (format nil "wrap(~a, ~a) & 0x~x" name type (1- (ash 1 width)))
          (ldb (byte width 0) number)))

(defun shift-argument (name type width number)
  "A signed field takes the upper bits of its type, so that its sign comes along."
  (let ((distance (- (find-type-bits type) width)))
    (values (format nil "wrap(~a, ~a) >> ~d" name type distance)
            (ash (cut-number number type) (- distance)))))

(defun draw-value (writer field)
  "An expression for the field, over an argument or as a constant, and the number that it gives."
  (let* ((source (writer-source writer))
         (index (draw-below source (length (writer-arguments writer))))
         (number (nth index (writer-arguments writer)))
         (name (format nil "value_~d" index))
         (type (field-type field)))
    (cond
      ((string= type "bool") (draw-truth source name number))
      ((is-chosen source 0.2d0) (draw-constant source field))
      ((is-signed type) (shift-argument name type (field-width field) number))
      (t (mask-argument name type (field-width field) number)))))

;; A layout holds fields, which may hold layouts.
(declaim (ftype function write-whole))

(defun write-member (writer field start)
  "The text that one field of a whole layout takes, which the model then holds."
  (if (field-inner field)
      (write-whole writer (field-inner field) (find-inner-start field start))
      (multiple-value-bind (text number) (draw-value writer field)
        (write-field (writer-memory writer) field start number)

        text)))

(defun write-whole (writer layout start)
  "The text of a layout with all its fields, which leaves 0 in every other bit."
  (let ((texts (loop for field in (layout-fields layout)
                     collect (format nil "~a = ~a"
                                     (field-name field)
                                     (write-member writer field start)))))
    (format nil "~a { ~{~a~^, ~} }"
            (layout-name layout)
            (shuffle (writer-source writer) texts))))

(defun replace-packet (writer)
  (fill (writer-memory writer) 0)
  (note-line writer (format nil "held = ~a" (write-whole writer (writer-layout writer) 0))))

(defun is-one-register (field)
  (and (field-inner field)
       (<= (layout-size (field-inner field)) 4)))

(defun replace-register (writer)
  "Writes the first part of a device that is one register, when it has such a part."
  (let ((field (find-if #'is-one-register (layout-fields (writer-layout writer)))))
    (when field
      (let ((start (find-inner-start field 0)))
        (fill (writer-memory writer) 0 :start start :end (+ start 4))

        (let ((text (write-whole writer (field-inner field) start)))
          (note-line writer (format nil "held.~a = ~a" (field-name field) text)))))))

(defun replace-whole (writer)
  "Writes every field at once: all of a packet, or one register of a device."
  (if (writer-is-device writer)
      (replace-register writer)
      (replace-packet writer)))

(defun find-word (field start)
  (floor (+ (* 8 start) (field-bit field)) 32))

(defun leave-flags (writer field start)
  "A write beside flags that take an acknowledge writes 0 to them, so that none of them clears."
  (unless (= (field-width field) 32)
    (loop for (other other-start) in (list-plain-fields (layout-fields (writer-layout writer)) 0 "")
          when (and (string/= (field-access other) "")
                    (= (find-word other other-start) (find-word field start)))
            do (write-field (writer-memory writer) other other-start 0))))

(defun set-field (writer field start path)
  (multiple-value-bind (text number) (draw-value writer field)
    (note-line writer (format nil "~a = ~a" path text))
    (leave-flags writer field start)
    (write-field (writer-memory writer) field start number)))

(defun shares-its-word (writer field start)
  "Whether an ordinary field stands in the word of a flag, so that the word is read first."
  (loop for (other other-start) in (list-plain-fields (layout-fields (writer-layout writer)) 0 "")
          thereis (and (string= (field-access other) "")
                       (= (find-word other other-start) (find-word field start)))))

(defun acknowledge-flag (writer field start path)
  (note-line writer (format nil "~a = true" path))

  (cond ((shares-its-word writer field start)
         (leave-flags writer field start)
         (write-field (writer-memory writer) field start 1))
        (t
         (write-word-alone (writer-memory writer) field start))))

(defun draw-plain-field (source fields start path)
  "One field of the fields, or of a layout among them, as list-plain-fields gives it."
  (let* ((field (choose source fields))
         (own-path (name-path path field)))
    (if (field-inner field)
        (draw-plain-field source
                          (layout-fields (field-inner field))
                          (find-inner-start field start)
                          own-path)
        (list field start own-path))))

(defun change-one-field (writer)
  "Writes or prints one field."
  (let ((source (writer-source writer)))
    (destructuring-bind (field start path)
        (draw-plain-field source (layout-fields (writer-layout writer)) 0 "held")
      (cond
        ((not (is-chosen source 0.75d0)) (show-field writer field start path))
        ((string= (field-access field) "") (set-field writer field start path))
        (t (acknowledge-flag writer field start path))))))

(defun draw-statement (writer)
  (if (is-chosen (writer-source writer) 0.15d0)
      (replace-whole writer)
      (change-one-field writer)))

(defun write-statements (writer)
  (show-all writer)

  (loop repeat (draw-range (writer-source writer) 3 15)
        do (draw-statement writer))

  (show-all writer))

(defun draw-writer (source is-device layout)
  "The arguments and the first bytes of one program, before its statements."
  (let* ((arguments (loop repeat *argument-count*
                          collect (draw-bits source 64)))
         (bytes (loop repeat (layout-size layout)
                      collect (draw-below source 256))))
    (values (make-writer :source source
                         :layout layout
                         :is-device is-device
                         :arguments arguments
                         :memory (replace (make-octets (length bytes)) bytes))
            bytes)))

(defun print-argument-read (index)
  (format nil "        value_~d = Show::argument(given, ~d)~%        _ = value_~d~%"
          index (1+ index) index))

(defun print-argument-reads (count)
  (format nil "~{~a~}"
          (loop for index below count
                collect (print-argument-read index))))

(defun print-settings (bytes)
  "The lines that put the first bytes of a device into its room."
  (format nil "~{~a~}"
          (loop for byte in bytes
                for index from 0
                collect (format nil "        room.bytes[first +% ~d] = ~d~%" index byte))))

(defun print-body (writer)
  (format nil "~{        ~a~%~}" (reverse (transcript-lines (writer-transcript writer)))))

(defun fill-template (template fillings)
  "The template with each word of the fillings replaced by its text."
  (loop with text = template
        for (word . filling) in fillings
        do (setf text (replace-text text word filling))
        finally (return text)))

(defun print-text (writer declarations bytes)
  (let* ((layout (writer-layout writer))
         (size (layout-size layout)))
    (fill-template (if (writer-is-device writer) *device-program* *packet-program*)
                   (list (cons "DECLARATIONS" declarations)
                         (cons "NAME" (layout-name layout))
                         (cons "SIZE" (princ-to-string size))
                         (cons "LAST" (princ-to-string (1- size)))
                         (cons "READS" (print-argument-reads *argument-count*))
                         (cons "BYTES" (format nil "~{~d~^, ~}" bytes))
                         (cons "SETTINGS" (print-settings bytes))
                         (cons "BODY" (print-body writer))))))

(defun list-output-lines (writer)
  "The lines that the program prints to its standard output."
  (split-lines (format nil "~{~a~}" (reverse (transcript-output (writer-transcript writer))))))

(defun write-program (seed)
  "The program of a seed, which takes numbers on its command line."
  (let* ((source (make-chance seed))
         (is-device (is-chosen source 0.5d0)))
    (multiple-value-bind (layout declarations) (draw-layouts source is-device)
      (multiple-value-bind (writer bytes) (draw-writer source is-device layout)
        (write-statements writer)

        (make-program :text (print-text writer declarations bytes)
                      :wanted (list-output-lines writer)
                      :proof "Flow"
                      :most-faults *most-faults*
                      :target (aref *targets* 0)
                      :arguments (writer-arguments writer)
                      :answers-on-output t
                      :shared-files '("build.ves" "show.ves"))))))
