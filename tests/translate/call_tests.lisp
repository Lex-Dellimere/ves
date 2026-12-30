;;;; The words that ves translate takes, the folders it writes, and how its result reads.

(defpackage :call-tests
  (:use :cl :ves-base :ves-base/patterns :checks :parts :translations))

(in-package :call-tests)

(defun list-all (folder)
  "The names of the files and folders in it."
  (append (list-files folder) (list-folders folder)))

(defun test-result-reads-as-ves ()
  (translate-only "shapes")

  (let ((loops (read-result "src/loops.ves"))
        (parser (read-result "src/parser.ves"))
        (flow (read-result "src/flow.ves")))
    (check-parts loops "for i in 0..(clamp(count, i64) - 1) {" "values: [i32; ..4096]")
    (check-that "the parser has a choice" (find-match "type \\w+: choice" parser))
    (check-that "nothing calls C" (not (contains "extern" (join-texts (list loops parser flow)))))
    (check-that "no value is thrown away" (not (contains "_ = " flow)))))

(defun test-a-struct-that-is-read-through-an-address-stays-one ()
  "A macro reads two bytes from an address inside the struct."
  (translate-only "shapes")

  (let ((port (read-result "src/port.ves")))
    (check-parts port
                 "read_word(port: Port) = u16 {"
                 "((port.frame[2] as u32) << 8) | (port.frame[3] as u32)"
                 "port.frame[first_word as u32 +% 1]"
                 "port.frame[end_at -% 1]")
    (check-that "no list of structs" (not (contains "[Port; " port)))))

(defun test-a-list-is-as-large-as-the-largest-that-goes-in ()
  "One call gives 64 bytes and the other a list whose size nobody tells."
  (translate-only "shapes")

  (check-parts (read-result "src/port.ves")
               "add_up(data: [u8; ..4096], length: u8)"
               "add_twice(data: [u8; ..4096], length: u8)"))

(defun test-nothing-runs-when-that-is-asked ()
  (let ((outcome (translate (list "--no-compare" (find-sample "apart") (place-result)))))
    (check-same "the exit code" (outcome-code outcome) 0)
    (check-that "nothing is told of answers"
                (not (contains "same answers" (outcome-output outcome))))
    (check-that "no program is made" (not (is-folder (place-result "made/build/compare"))))))

(defun test-computer-without-cc-says-so ()
  (let ((outcome (translate (list (find-sample "apart") (place-result))
                            :environment `(("PATH" . ,*work-folder*)))))
    (check-parts (outcome-output outcome) "this computer has no C compiler")
    (check-that "the module is there" (is-file (place-result "made/src/longs.ves")))))

(defun test-full-target-is-left-alone ()
  (write-text (place-result "made/notes.txt") "mine")

  (let ((outcome (translate (list (find-sample "apart") (place-result)))))
    (check-same "the exit code" (outcome-code outcome) 2)
    (check-parts (outcome-errors outcome) "already")
    (check-same "what stands there" (list-all (place-result)) '("notes.txt"))))

(defun check-refused (words)
  (let ((outcome (translate words)))
    (check-same "the exit code" (outcome-code outcome) 2)
    (check-that "ves translate says why" (starts-with "ves translate: " (outcome-errors outcome)))))

(defun test-folder-without-c-is-refused ()
  (make-folder (place-result "empty"))

  (check-each #'check-refused
              (list (list (place-result "empty")) '())
              :name #'identity)
  (check-parts (outcome-errors (translate (list (place-result "missing"))))
               (format nil "There is no file and no folder at ~A." (place-result "missing")))

  (check-same "what stands there" (list-all *work-folder*) '("empty")))

(defun test-target-lies-beside-the-folder ()
  (let ((source (read-text (join-path (find-sample "apart") "longs.c"))))
    (write-text (place-result "given/longs.c") source)
    (translate (list "--no-compare" "given/") :folder *work-folder*)
    (check-that "the module is there" (is-file (place-result "given_ves/src/longs.ves")))
    (check-same "what stands with the C files" (list-all (place-result "given")) '("longs.c"))))
