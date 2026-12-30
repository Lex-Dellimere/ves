;;;; The text of a program of loop functions and the reactor that calls each of them twice.

(defpackage :loop-figures-text
  (:use :cl :loop-figures-walks)
  (:export #:*settings* #:print-program))

(in-package :loop-figures-text)

(defparameter *settings* "flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = FeatherF405,
    regions = [flash, sram],
    proof = Flow,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
"
  "The build.ves of such a program.")

(defun type-name (walk parameter)
  (string-capitalize (format nil "~a~a" (walk-name walk) (parameter-name parameter))))

(defun print-types (walk)
  (loop for parameter in (walk-parameters walk)
        collect (format nil "type ~a: ~a ? ~d..~d"
                        (type-name walk parameter) (parameter-base-type parameter)
                        (parameter-low parameter) (parameter-high parameter))))

(defun print-function-lines (walk)
  "The third line is that of the loop."
  (let ((place (if (walk-goes-down walk)
                   (format nil "~d - at" (1- *list-length*))
                   "at")))
    (list (format nil "~a(list: [u32; ~d], ~{~a: ~a~^, ~}) = u32 {"
                  (walk-name walk) *list-length*
                  (loop for parameter in (walk-parameters walk)
                        append (list (parameter-name parameter) (type-name walk parameter))))
          "    _ = start ^ end"
          (format nil "    for at in ~a..~a, reduce sum: u32 = 1 {"
                  (edge-text (walk-first-edge walk)) (edge-text (walk-last-edge walk)))
          (format nil "        (sum *% 3) +% list[~a]" place)
          "    }"
          "}")))

(defun print-call (walk more)
  "The build knows no more of an argument than its type."
  (format nil "        sum = sum ^ ~a(list, ~{~a~^, ~})"
          (walk-name walk)
          (loop for parameter in (walk-parameters walk)
                collect (format nil "clamp(wrap(z +% ~d, ~a), ~a)"
                                more (parameter-base-type parameter) (type-name walk parameter)))))

(defun print-reactor-lines (walks)
  (append (list "reactor Main {"
                "    on start {"
                "        z = Atomic::read(zero)"
                (format nil "        list: [u32; ~d] = map(0..~d, (at) -> wrap(at, u32) *% 77 +% z)"
                        *list-length* (1- *list-length*))
                "        var sum: u32 = z")
          (loop for walk in walks
                collect (print-call walk 3)
                collect (print-call walk 50))
          (list "        Log::info(\"sum {sum}\")"
                "        Bare::exit(0)"
                "    }"
                "}")))

(defun print-program (walks)
  "The text, with the line of each loop noted in its walk."
  (let ((lines (list "" "zero: atomic u32 = 0")))
    (dolist (walk walks)
      (setf lines (append (list "") (reverse (print-types walk)) lines))
      (setf (walk-line walk) (+ (length lines) 3))
      (setf lines (append (list "") (reverse (print-function-lines walk)) lines)))

    (format nil "~{~a~%~}" (append (reverse lines) (print-reactor-lines walks)))))
