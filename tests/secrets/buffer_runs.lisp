;;;; Drops a DMA transfer of secret bytes by a restart, on the simulated Pico 2:
;;;; sbcl --script buffer_runs.lisp [NAME ...]

;; Each program in buffers/ faults while a transfer runs, and its reactor starts again. In owned the
;; buffer has a name, and in pooled it came out of a pool. The program journal keeps what came in
;; and clears its own copy, and the ROM leaves each page it writes on its stack, as a chip might.
;; No four bytes in a row of what came in may stand in RAM at the end.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (ves-base:project-path "tests/boards/simulator/load_simulator.lisp"))

(defpackage :buffer-runs
  (:use :cl :ves-base)
  (:shadowing-import-from :pico2 #:start-program)
  (:import-from :pico2 #:make-pico2 #:run-to)
  (:import-from :core-state #:register)
  (:import-from :chip-state
                #:chip-core #:chip-listeners #:chip-memory #:listeners-page #:memory-flash
                #:memory-ram #:+ram+)
  (:import-from :octets #:read-little)
  (:import-from :words #:write-hex)
  (:import-from :serial-port #:give-octets)
  (:import-from :uf2-image #:load-uf2))

(in-package :buffer-runs)

(defconstant +key-size+ 12)
(defconstant +piece+ 4)
(defconstant +depth+ 768 "How far below the stack the ROM leaves a page.")
(defconstant +empty+ #xFF)

(defparameter *folder* (join-path (this-folder) "buffers"))

(defparameter *times* '(("journal" 0.5d0 0.6d0))
  "When the key comes and when the run ends, for programs that need longer than the others.")

(defparameter *usual-times* '(0.02d0 0.06d0))

(defun build-program (name folder)
  (let ((place (join-path folder name)))
    (copy-folder (join-path *folder* name) place)

    (let ((outcome (run-program (list (find-compiler) place)
                                :join-errors t :seconds 60 :stack :unlimited))
          (program (join-path place "build/program.uf2")))
      (unless (is-file program)
        (error "~A does not build: ~A" name (outcome-output outcome)))

      program)))

(defun make-key ()
  (let ((chance (make-random-state t))
        (key (make-array +key-size+ :element-type '(unsigned-byte 8))))
    (map-into key (lambda () (random 256 chance)))))

(defun leave-page (chip data count)
  "Puts the bytes that a write adds to a page on the stack that the caller gave the ROM."
  (let ((ram (memory-ram (chip-memory chip)))
        (rest (- (register (chip-core chip) 13) +ram+ +depth+)))
    (dotimes (index count)
      (let ((octet (aref ram (+ (- data +ram+) index))))
        (unless (= octet +empty+)
          (setf (aref ram (+ rest index)) octet))))))

(defun run-with-key (name program key)
  "The chip at the end of a run in which the key came to its serial port."
  (destructuring-bind (arrival end) (or (rest (assoc name *times* :test #'string=))
                                        *usual-times*)
    (let ((chip (make-pico2)))
      (setf (listeners-page (chip-listeners chip))
            (lambda (data count) (leave-page chip data count)))
      (load-uf2 chip program)
      (start-program chip)
      (give-octets chip :uart0 key arrival)

      (let ((reason (run-to chip end)))
        (when reason
          (error "~A stopped early: ~A" name reason)))

      chip)))

(defun list-pieces (key)
  "Each four bytes of the key in a row, as the number that they make."
  (loop for place from 0 to (- +key-size+ +piece+)
        collect (read-little key place +piece+)))

(defun find-pieces (ram key)
  "The first place of each piece that stands in the RAM, in the order of the key."
  (let ((pieces (list-pieces key))
        (places (make-hash-table)))
    (loop for place from 0 to (- (length ram) +piece+)
          for piece = (find (read-little ram place +piece+) pieces)
          when (and piece (not (gethash piece places)))
            do (setf (gethash piece places) place))

    (loop for piece in pieces
          for place = (gethash piece places)
          when place
            collect place)))

(defun check-buffer (name)
  "NIL, or what is wrong."
  (with-work-folder (folder)
    (let* ((key (make-key))
           (chip (run-with-key name (build-program name folder) key))
           (memory (chip-memory chip))
           (places (find-pieces (memory-ram memory) key)))
      (cond ((and (string= name "journal") (not (search key (memory-flash memory))))
             "the journal did not reach the flash")
            (places
             (format nil "~A leaves ~D pieces of the key, the first at ~A"
                     name (length places) (write-hex (first places))))))))

(defun main (&key words)
  (report-tally (check-all #'check-buffer (or words (list-folders *folder*)) :jobs 2)
                "leave nothing"))

(run-driver #'main
            :about "Tests that no secret is left behind a DMA transfer. VES names the compiler."
            :words "names of programs in buffers/, or none for all")
