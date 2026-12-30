;;;; Hashes, counters, sectors, links and boot stages that a program gets wrong.

(require :misuses (merge-pathnames "misuses.lisp" *load-truename*))

(defpackage :firmware-misuses
  (:use :cl :misuses)
  (:export #:list-firmware-misuses))

(in-package :firmware-misuses)

(defun make-ended-counter ()
  (let ((start "var counter = Counters::start_for_new_key(0, 1)")
        (use (list "when Counters::take_next(counter, (_) -> true) {"
                   "    Some(number) -> {"
                   "        _ = Counters::spend(number)"
                   "    }"
                   "    Nothing -> none"
                   "}"))
        (end "Counters::retire(counter)"))
    (make-misuse "a counter gives a number after its end"
                 *moved*
                 (append (list start) use (list end))
                 (append (list start end) use))))

(defun list-counter-misuses ()
  (flet ((start (first step)
           (list (format nil "counter = Counters::start_for_new_key(~D, ~D)" first step)
                 "Counters::retire(counter)")))
    (list (make-misuse "a counter that stores no limit ahead" *no-proof* (start 0 1) (start 0 0))
          (make-misuse "a new key that starts at 2" *no-proof* (start 1 1) (start 2 1))
          (make-ended-counter))))

(defun list-branch (value)
  (list (format nil "when ~A {" value)
        "    0 -> Linux::exit(1)"
        "    _ -> none"
        "}"))

(defun list-hash-misuses ()
  (let ((start "var hasher = SHA512::start()")
        (add "SHA512::add(hasher, \"text\")")
        (finish "_ = SHA512::finish(hasher)")
        (stream "var stream = SHAKE128::make_stream(\"text\")")
        (sponge "var hasher = SHA3::start_256()")
        (forget "SHA3::forget(hasher)"))
    (list (make-misuse "a hash takes bytes after its end"
                       *moved*
                       (list start add finish)
                       (list start finish add))
          (make-misuse "a stream takes bytes"
                       *other-type*
                       (list stream "SHAKE128::forget(stream)")
                       (list stream "SHAKE128::add(stream, \"more\")"))
          (make-misuse "the sponge of a hash is changed"
                       *sealed*
                       (list sponge forget)
                       (list sponge "hasher.sponge.place = 0" forget))
          (make-misuse "a branch depends on a digest"
                       *secret*
                       (list "_ = SHA512::hash(\"text\")")
                       (cons "digest = SHA512::hash(\"text\")" (list-branch "digest[0]"))))))

(defun make-changed-key ()
  (let ((setup (list (write-secret-bytes 16) "var key = GCM::make_key(bytes, 16)"))
        (forget "GCM::forget(key)"))
    (make-misuse "the tag size of a key is changed"
                 *sealed*
                 (append setup (list forget))
                 (append setup (list "key.tag_size = 4" forget)))))

(defun list-sector (size)
  (list (write-secret-bytes 16)
        "other: secret [u8; 16] = map(0..15, (_) -> 9)"
        (format nil "var sector: [u8; ~D] = ~A" size (write-zeros size))
        "when XTS::make_key(bytes, other) {"
        "    Some(key) -> XTS::encrypt(key, 7, sector)"
        "    Nothing -> none"
        "}"))

(defun list-wrapping (size)
  (list (write-secret-bytes 32)
        "key = KeyWrap::make_key(bytes)"
        (format nil "kept: [u8; ~D] = ~A" size (write-zeros size))
        "_ = KeyWrap::wrap_secret(key, kept)"))

(defun list-link (last-line)
  (list (write-secret-bytes 16)
        (format nil "var frame: [u8; 60] = ~A" (write-zeros 60))
        (format nil "channel: MACsec::Channel = ~A" (write-zeros 8))
        "var sender = MACsec::open_sender(channel, 1, bytes, 10)"
        "var receiver = MACsec::open_receiver(channel, 1, bytes, 0)"
        "_ = MACsec::seal(sender, frame)"
        last-line))

(defun list-boot (last-lines)
  (list* (write-secret-bytes 32)
         "stage = DICE::start(bytes)"
         "none_hidden = DICE::nothing_hidden"
         (format nil "~{~A~}" '("measured = DICE::Measured { "
                                "code = none_hidden, settings = none_hidden, "
                                "authority = none_hidden, mode = Normal }"))
         "next = DICE::enter(stage, measured, none_hidden)"
         last-lines))

(defun list-storage-misuses ()
  (list (make-misuse "a sector is no whole number of blocks" *broken*
                     (list-sector 512) (list-sector 500))
        (make-misuse "a wrapped secret has 20 bytes" *broken*
                     (list-wrapping 24) (list-wrapping 20))))

(defun list-link-misuses ()
  (let ((right (list-link "_ = MACsec::open(receiver, frame)")))
    (list (make-misuse "the answer of MACsec::open is ignored"
                       *unused* right (list-link "MACsec::open(receiver, frame)"))
          (make-misuse "the sending side opens a frame"
                       *other-type* right (list-link "_ = MACsec::open(sender, frame)")))))

(defun list-boot-misuses ()
  (let* ((forget "DICE::forget(next)")
         (right (list-boot (list forget))))
    (list (make-misuse "a boot stage is used after the next began"
                       *moved* right (list-boot (list forget "DICE::forget(stage)")))
          (make-misuse "a branch depends on a boot stage"
                       *secret* right
                       (list-boot (append (list-branch "next.identity[0]") (list forget)))))))

(defun list-firmware-misuses ()
  (append (list-counter-misuses)
          (list-hash-misuses)
          (list (make-changed-key))
          (list-storage-misuses)
          (list-link-misuses)
          (list-boot-misuses)))

(provide :firmware-misuses)
