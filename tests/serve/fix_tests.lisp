;;;; Fixes for the messages of the checker. Each is applied, and the message has to go away.

(defpackage :fix-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :fixes))

(in-package :fix-tests)

;;; A project with many faults

(defparameter *faults* "src/tools/faults.ves")

(defun list-faults (workspace text)
  (list-shown workspace (show-text workspace text *faults*) *faults*))

(defun check-action (workspace text fault action count)
  "A fix that ends with -> leaves the rest to the person, so there may be as many faults as before."
  (let* ((title (read-field action "title"))
         (edits (list-edits workspace action *faults*))
         (left (list-faults workspace (apply-edits text edits))))
    (check-that (format nil "the title ~S leaves out the word help" title)
                (not (starts-with "help:" title)))
    (check-that (format nil "the message goes away after ~A" title)
                (notany (lambda (other)
                          (string= (read-field other "message") (read-field fault "message")))
                        left))
    (check-that (format nil "~A leaves fewer faults than ~D, here ~D" title count (length left))
                (or (ends-with "->" title)
                    (< (length left) count)))))

(defun check-fixes-of-fault (workspace text fault count)
  (let ((actions (ask-fixes workspace (read-field fault "range") *faults*)))
    (check-that "it has a fix" actions)

    (dolist (action actions)
      (check-action workspace text fault action count)
      (show-text workspace text *faults*))))

(defun test-each-fix-mends-its-fault ()
  (with-workspace (workspace (copy-project "faults"))
    (let* ((text (open-file workspace :name *faults*))
           (faults (list-faults workspace text)))
      (check-that "there are faults" (> (length faults) 10))
      (check-each (lambda (fault)
                    (check-fixes-of-fault workspace text fault (length faults)))
                  faults
                  :name (lambda (fault) (read-field fault "message"))))))

;;; Fixes of the checker, each in a project of its own

(defparameter *build* (read-source "build.ves"))
(defparameter *exits* "Linux::exit(0)")

(defparameter *build-of-board*
  (replace-once *build* "target = LinuxX86_64" "board = FeatherF405"))

(defun write-poke (parameter)
  (list-lines (format nil "poke(~Aport: USART) = none {" parameter)
              "    port.baud = 139"
              "}"))

(defun write-peek (parameter)
  (list-lines (format nil "peek(~Aport: USART) = u32 {" parameter)
              "    when wait port.status.received within 100 cycles {"
              "        Done(_) -> {"
              "            _ = port.data"
              "            1"
              "        }"
              ""
              "        Late -> 0"
              "    }"
              "}"))

(defun write-lender (function call)
  "A program for a board that lends its serial port to a function."
  (format nil "~A~%reactor Main {~%    owns uart: USART = Board::console~%~%    on start {~%~
               ~8T~A~%    }~%}~%"
          function call))

(defun write-trigger (trigger)
  (list-lines "reactor Main {"
              (format nil "    on ~A {" trigger)
              "        Linux::exit(0)"
              "    }"
              "}"))

(defun write-claim (claim)
  (program-below (format nil "f() = u32 {~%    1~%} $ {~%    ~A~%}~%~%" claim)
                 "Linux::exit(wrap(f(), u8))"))

(defun write-listed (value)
  (program "xs: [u8; 3] = [1, 2, 3]" (format nil "Linux::exit(wrap(~A, u8))" value)))

(defun write-number (value)
  (program (format nil "n: u32 = ~A" value) "Linux::exit(wrap(n, u8))"))

(defun write-loop (sign)
  (program "xs: [u8; 3] = [1, 2, 3]"
           "n = length(xs)"
           (format nil "for i in 0..(n ~A 1) {" sign)
           "    _ = i"
           "}"
           *exits*))

(defparameter *mended-programs*
  `(("a trigger" ,(write-trigger "strat") ,(write-trigger "start"))
    ("a claim" ,(write-claim "publc") ,(write-claim "public"))
    ("length as a field" ,(write-listed "xs.length") ,(write-listed "length(xs)"))
    ("0b101" ,(write-number "0b101") ,(write-number "0x5"))
    ("0o17" ,(write-number "0o17") ,(write-number "0xF"))
    ("10u32" ,(write-number "10u32") ,(write-number "10"))
    ("100UL" ,(write-number "100UL") ,(write-number "100"))
    ("10_u32" ,(write-number "10_u32") ,(write-number "10"))
    ("1_u8" ,(write-number "1_u8") ,(write-number "1"))
    ("1_000u32" ,(write-number "1_000u32") ,(write-number "1_000"))
    ("a loop to one less" ,(write-loop "-|") ,(write-loop "-"))))

(defparameter *mended-programs-of-boards*
  `(("a write to a lent device"
     ,(write-lender (write-poke "") "poke(uart)")
     ,(write-lender (write-poke "change ") "poke(uart)"))
    ("a read that changes a lent device"
     ,(write-lender (write-peek "") "_ = peek(uart)")
     ,(write-lender (write-peek "change ") "_ = peek(uart)"))))

(defparameter *mended-builds*
  `(("a field of the project" ,(replace-once *build* "proof" "prof"))
    ("a proof level" ,(replace-once *build* "Errors" "Erors"))
    ("a target" ,(replace-once *build* "LinuxX86_64" "LinuxX86_46"))))

(defun check-mended-program (build broken wanted)
  (with-workspace (workspace (make-files "build.ves" build *main* broken))
    (open-file workspace)
    (check-only-fix workspace (check-main workspace) wanted)))

(defun check-mended-build (broken)
  (with-workspace (workspace (make-files "build.ves" broken *main* (program *exits*)))
    (open-file workspace)
    (open-file workspace :name "build.ves")
    (check-only-fix workspace (check-main workspace) *build* :name "build.ves")))

(defun test-fixes-of-the-checker ()
  (check-each (lambda (row)
                (check-mended-program *build* (second row) (third row)))
              *mended-programs*)
  (check-each (lambda (row)
                (check-mended-program *build-of-board* (second row) (third row)))
              *mended-programs-of-boards*)
  (check-each (lambda (row)
                (check-mended-build (second row)))
              *mended-builds*))

(defparameter *wide-count*
  (program-below (list-lines "f(n: u64) = none {"
                             "    for i in 0..(n -| 1) {"
                             "        _ = i"
                             "    }"
                             "}"
                             "")
                 "f(3)"
                 *exits*))

(defun test-a-count-that-fills-64-bits-has-no-fix ()
  (with-workspace (workspace (make-files "build.ves" *build* *main* *wide-count*))
    (open-file workspace)

    (let ((shown (list-shown workspace (check-main workspace))))
      (when shown
        (check-same "fixes" (ask-fixes workspace (read-field (first shown) "range")) '())))

    (check-that "the build tells V0222"
                (some (lambda (line) (contains "V0222" line)) (list-refusals workspace)))))
