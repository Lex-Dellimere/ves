;;;; Tests stdlib/pages: QEMU walks the page tables that a program makes, and says what they map.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :pages-tests
  (:use :cl :ves-base))

(in-package :pages-tests)

(defparameter *project* (project-path "tests/pages/tables"))

(defparameter *answers*
  '("Finished" "Finished" "Finished" "Finished" "Finished" "Finished" "Finished"
    "Misplaced" "Misplaced" "Misplaced" "Taken" "Misplaced" "NoRoom"
    "509" "16797696" "16781312" "16809984" "0" "305")
  "What each call of the program has to answer, and the frames that it takes.")

(defparameter *register-packets*
  '("P1e=2000000000000000" "P20=000d000000000000" "P1d=0000100000000000" "P1b=1100008000000000")
  "CR4 with PAE, EFER with long mode and NXE, CR3 with 0x100000, and CR0 with paging.")

(defparameter *few-pages*
  '("0000000000000000: 0000000000000000 X-P-----W"
    "0000004000000000: 0000000012345000 -------U-"
    "ffff800000000000: 00000000fee00000 X----CT-W"
    "ffffffff80000000: 0000000000200000 ---------"
    "ffffffff80001000: 0000000000201000 ---------"
    "ffffffff80002000: 0000000000202000 ---------"
    "ffffffff80003000: 0000000000205000 X-----T--")
  "Pages as QEMU lists them. X stands for never run, P for 2 MB, C and T for caching, U for user.")

(defun run-or-stop (words)
  "Runs a program and gives what it printed. The test ends when the program fails."
  (let ((outcome (run-program words :join-errors t :seconds 300)))
    (unless (has-succeeded outcome)
      (error "~a fails: ~a" (first words) (outcome-output outcome)))

    (outcome-output outcome)))

(defun list-small-pages ()
  "The 256 pages of the last of 5 MB, which are mapped to themselves."
  (loop for address from #x400000 below #x500000 by 4096
        collect (format nil "~(~16,'0x~): ~(~16,'0x~) X-------W" address address)))

(defun make-gdb-words (tables)
  (let ((machine (format nil "target remote | timeout 60 qemu-system-x86_64 -S -gdb stdio ~
                              -accel tcg -m 64 -nodefaults -display none ~
                              -device loader,file=~a,addr=0x100000,force-raw=on"
                         tables))
        (packets (loop for packet in *register-packets*
                       collect (format nil "maint packet ~a" packet))))
    (append (list "gdb" "-nx" "-batch" "-ex" "set architecture i386:x86-64" "-ex" machine)
            (loop for command in (append packets '("monitor info tlb" "kill"))
                  append (list "-ex" command)))))

(defun is-page-line (line)
  (and (> (length line) 34)
       (string= (subseq line 16 18) ": ")
       (every (lambda (letter) (digit-char-p letter 16)) (subseq line 0 16))))

(defun list-pages (tables)
  "Gives the pages that QEMU finds in the tables."
  (let ((outcome (run-program (make-gdb-words tables) :join-errors t :seconds 60)))
    (loop for line in (split-lines (outcome-output outcome))
          for trimmed = (string-right-trim '(#\Return #\Space) line)
          when (is-page-line trimmed)
            collect trimmed)))

(defun compare-lists (found wanted)
  (append (loop for line in (set-difference wanted found :test #'string=)
                collect (format nil "missing: ~a" line))
          (loop for line in (set-difference found wanted :test #'string=)
                collect (format nil "not wanted: ~a" line))))

(defun check-answers (printed)
  (unless (equal (split-lines printed) *answers*)
    (list (format nil "the program says ~a" printed))))

(defun count-outcome (tally name faults)
  (if faults
      (count-bad tally (format nil "~a~{~%    ~a~}" name faults))
      (count-good tally name)))

(defun run-tests (&key)
  (let ((tally (make-tally)))
    (with-work-folder (folder)
      (let ((copy (copy-folder *project* (join-path folder "tables") :except '("build")))
            (tables (join-path folder "tables.bin")))
        (run-or-stop (list (find-compiler) copy))

        (let ((printed (run-or-stop (list (join-path copy "build/program") tables))))
          (count-outcome tally "the answers of the calls" (check-answers printed))
          (count-outcome tally
                         "the pages that QEMU finds"
                         (compare-lists (list-pages tables)
                                        (append *few-pages* (list-small-pages)))))))

    (report-tally tally "tests of pages pass")))

(run-driver #'run-tests :about "Tests stdlib/pages with the page walker of QEMU.")
