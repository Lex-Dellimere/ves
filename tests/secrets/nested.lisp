;;;; Secrets inside of random nested types: read by their path, and raw, byte by byte.

(defpackage :nested-secrets
  (:use :cl :ves-base :ves-base/seeded-random :more-random
        :secret-linux :secret-seeds :refusal-messages :nested-types)
  (:export #:test-nested #:test-raw-nested))

(in-package :nested-secrets)

(defparameter *target* "LinuxX86_64")

(defparameter *numbers* '(("u8" . 200) ("u16" . 60000) ("u32" . 4000000000))
  "The values of a type stay below its number.")

(defparameter *sizes* '(("u8" . 1) ("u16" . 2) ("u32" . 4) ("u64" . 8)))

(defparameter *secret-byte* #xA5)

(defparameter *plain-byte* #x11)

(defparameter *asks-for-the-size* "9999")

(defparameter *raw-program* "
reactor Main {
    owns out: Stdout = stdout
    owns words: Arguments = arguments
    owns store: Region = ram
    var given: ~a = ~a

    on start {
        at = Show::argument(words, 1)
        when at {
            9999 -> {
                Show::unsigned(out, ~a::size)
                Linux::exit(0)
            }
            _ -> none
        }

        place = bits(ref given, usize) +% at
        got: untrusted u8 = Memory::read(store, bits(place, addr))
        Show::unsigned(out, validate(got))
        given = ~a
        Linux::exit(0)
    }
}
")

(defparameter *path-program* "
read(given: ~a) = u32 {
    ~a
}

reactor Main {
    owns out: Stdout = stdout
    var n: u32 = 1

    on start {
        given: ~a = ~a
        Show::unsigned(out, read(given))
        n = 2
        Linux::exit(0)
    }
}
")

(defun draw-number (writer is-chosen-way)
  "The chosen number is secret, and so is every second of the others."
  (let* ((source (type-writer-source writer))
         (row (choose source *numbers*))
         (number (draw-range source 1 (cdr row)))
         (is-secret (or is-chosen-way (not (is-chosen source 0.5d0)))))
    (make-nested :kind (if is-secret (hide-type writer (car row)) (car row))
                 :value (format nil "~d" number)
                 :answer (when is-chosen-way number))))

(defun print-path-program (writer nested is-opened)
  (let ((path (format nil "given~a" (nested-path nested)))
        (kind (nested-kind nested)))
    (format nil "~a~?"
            (print-declarations writer)
            *path-program*
            (list kind
                  (if is-opened (format nil "declassify(~a)" path) path)
                  kind
                  (nested-value nested)))))

(defun judge-opened-path (compiler folder source answer)
  "The program has to print the number that stands at the end of the path."
  (let* ((built (build-source compiler folder *target* source))
         (printed (if (built-program built)
                      (outcome-output (run-on-target (built-program built) *target*))
                      (built-messages built))))
    (unless (equal (split-words printed) (list (format nil "~d" answer)))
      (format nil "wants ~d and gets ~a" answer (cut-text printed 300)))))

(defun judge-closed-path (compiler folder source)
  "Without declassify the build has to stop because of the secret."
  (let* ((messages (built-messages (build-source compiler folder *target* source)))
         (found (find-own-error messages)))
    (unless (and found (names-the-secret found))
      (format nil "lets a secret out: ~a" (cut-text messages 300)))))

(defun judge-path (compiler folder seed)
  (let* ((writer (make-type-writer :source (make-chance seed) :draw-number #'draw-number))
         (nested (draw-nested writer t 0))
         (complaint (or (judge-opened-path compiler
                                           (join-path folder "opened")
                                           (print-path-program writer nested t)
                                           (nested-answer nested))
                        (judge-closed-path compiler
                                           (join-path folder "closed")
                                           (print-path-program writer nested nil)))))
    (when complaint
      (format nil "seed ~d ~a" seed complaint))))

(defun test-nested (compiler)
  (collect-complaints (lambda (folder seed) (judge-path compiler folder seed))
                      (list-seeds 60)))

(defun fill-with (byte size)
  "The number whose bytes are all the same."
  (loop for index below size
        sum (ash byte (* 8 index))))

(defun draw-filled-number (writer is-chosen-way)
  "A number with one byte everywhere, which tells whether it is secret."
  (let* ((source (type-writer-source writer))
         (row (choose source *sizes*))
         (is-secret (or is-chosen-way (is-chosen source 0.4d0)))
         (byte (if is-secret *secret-byte* *plain-byte*)))
    (make-nested :kind (if is-secret (hide-type writer (car row)) (car row))
                 :value (format nil "~d" (fill-with byte (cdr row))))))

(defun print-raw-program (writer nested)
  (let ((kind (nested-kind nested))
        (value (nested-value nested)))
    (format nil "~a~?" (print-declarations writer) *raw-program* (list kind value kind value))))

(defun ask-program (program word)
  (outcome-output (run-on-target program *target* (list word))))

(defun find-secret-byte (program)
  "The first place at which a raw read gives a byte of a secret."
  (loop for place below (parse-integer (ask-program program *asks-for-the-size*) :junk-allowed t)
        for printed = (ask-program program (format nil "~d" place))
        when (equal (split-words printed) (list (format nil "~d" *secret-byte*)))
          return place))

(defun judge-raw-bytes (compiler folder seed)
  (let* ((writer (make-type-writer :source (make-chance seed) :draw-number #'draw-filled-number))
         (source (print-raw-program writer (draw-record writer t 0)))
         (built (build-source compiler folder *target* source)))
    (if (built-program built)
        (let ((place (find-secret-byte (built-program built))))
          (when place
            (format nil "seed ~d gives a secret byte at ~d" seed place)))
        (format nil "seed ~d does not build: ~a" seed (cut-text (built-messages built) 300)))))

(defun test-raw-nested (compiler)
  (collect-complaints (lambda (folder seed) (judge-raw-bytes compiler folder seed))
                      (list-seeds 40)))
