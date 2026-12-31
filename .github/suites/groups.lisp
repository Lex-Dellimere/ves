;;;; The groups of test suites: the name, minutes, last line and command of each.

(in-package :run-suites)

(defstruct suite
  name
  minutes
  wanted
  command
  environment
  tries)

(defun describe-suite (name minutes wanted command &key environment (tries 1))
  "The wanted pattern is the line that a whole run ends with."
  (make-suite :name name
              :minutes minutes
              :wanted wanted
              :command command
              :environment environment
              :tries tries))

(defun call-lisp (path &rest words)
  (append (list "sbcl" "--script" path) words))

(defun call-own-check (name)
  (call-lisp ".github/own_checks.lisp" name))

(defun name-compiler ()
  "The path of the compiler as the suites get it."
  (environment-text "VES" (project-path "build/ves")))

(defun list-library-checks ()
  (describe-suite "library_checks" 5 "library modules hold"
                  (call-lisp "tests/run_library_checks.lisp")))

(defun list-shown-code ()
  (describe-suite "shown_code" 2 "^[0-9]+ of [0-9]+ pieces of code in the texts of modules build"
                  (call-lisp "tests/library/shown_code.lisp")))

(defun list-library-pages ()
  (describe-suite "library_pages" 2 "matches" (call-own-check "pages")))

(defun list-quick-suites ()
  (list
   (describe-suite "keys" 1 "^no key found" (call-own-check "keys"))
   (describe-suite "itself" 5 "^the seed builds itself" (call-own-check "itself"))
   (describe-suite "refused" 10 "^[0-9]+ of [0-9]+ are refused"
                   (call-lisp "tests/run_refused.lisp"))
   (describe-suite "programs" 10 "^[0-9]+ of [0-9]+ programs pass"
                   (call-lisp "tests/run_programs.lisp"))
   (describe-suite "deep" 5 "^[0-9]+ of [0-9]+ deep programs" (call-lisp "tests/deep/run.lisp"))
   (describe-suite "boards" 10 "^[0-9]+ of [0-9]+ board programs pass"
                   (call-lisp "tests/run_boards.lisp"))
   (describe-suite "boards_small" 10 "^[0-9]+ of [0-9]+ board programs pass"
                   (call-lisp "tests/run_boards.lisp")
                   :environment '(("CODE" . "Small")))
   (describe-suite "programs_small" 10 "^[0-9]+ of [0-9]+ programs pass"
                   (call-lisp "tests/run_programs.lisp")
                   :environment '(("CODE" . "Small")))
   (describe-suite "pages" 5 "^[0-9]+ of [0-9]+ tests of pages pass"
                   (call-lisp "tests/run_pages.lisp"))
   (describe-suite "files" 8 "^[0-9]+ of [0-9]+ tests of files on a card pass"
                   (call-lisp "tests/run_files.lisp"))
   (describe-suite "limits" 5 "^[0-9]+ of [0-9]+ limits hold"
                   (call-lisp "tests/run_limits.lisp"))
   (describe-suite "double_unit" 5 "^the f64 unit of the RP2350 is right"
                   (call-lisp "tests/double_unit/run.lisp"))
   (describe-suite "commands" 5 "^[0-9]+ of [0-9]+ commands answer"
                   (call-lisp "tests/run_commands.lisp"))
   (describe-suite "examples" 5 "^[0-9]+ of [0-9]+ examples hold"
                   (call-lisp "tests/run_examples.lisp"))
   (list-library-checks)
   (list-shown-code)
   (list-library-pages)))

(defun list-reference-suites ()
  (list (describe-suite "reference" 15 "^[0-9]+ of [0-9]+ cases hold"
                        (call-lisp "tests/reference/run.lisp"))))

(defun describe-target-programs (target)
  (describe-suite (format nil "programs_~A" target)
                  15
                  "^[0-9]+ of [0-9]+ programs pass"
                  (call-lisp "tests/run_programs.lisp")
                  :environment (list (cons "TARGET" target))))

(defun list-processor-suites ()
  (append
   (mapcar #'describe-target-programs
           '("LinuxArm64" "LinuxRISCV64" "LinuxRISCV32" "LinuxThumb" "LinuxCortexM0"
             "QemuVirt64" "QemuPC"))
   (list (describe-suite "hosts" 10 "LinuxRISCV64 makes equal bytes"
                         (call-lisp "tests/run_hosts.lisp"))
         (describe-suite "rights" 5 "^[0-9]+ of [0-9]+ files have the right rights"
                         (call-lisp "tests/run_rights.lisp"))
         (describe-suite "stripped" 5 "^[0-9]+ of [0-9]+ programs survive"
                         (call-lisp "tests/run_stripped.lisp")))))

(defun describe-moved-boards (machine)
  "The board tests, built for another machine than the one they name."
  (describe-suite (format nil "boards_~A" machine) 10 "^[0-9]+ of [0-9]+ board programs pass"
                  (call-lisp "tests/run_boards.lisp")
                  :environment (list (cons "VIRT" machine))))

(defun describe-machine (name)
  "A board program on the simulated Pico 2 with the machine that it steers."
  (describe-suite (format nil "machine_~A" name) 8 "claims about the .* hold$"
                  (call-lisp (format nil "tests/machines/~A.lisp" name))))

(defun list-machine-suites ()
  (mapcar #'describe-machine '("fly" "launch" "drive" "turn" "slide" "lean" "point" "roll")))

(defun list-device-suites ()
  (list
   (describe-moved-boards "pico")
   (describe-moved-boards "microbit")
   (describe-moved-boards "pc")
   (describe-suite "kernels" 5 "^[0-9]+ of [0-9]+ kernels answer"
                   (call-lisp "tests/run_kernels.lisp"))
   (describe-suite "kernel_programs" 5 "^[0-9]+ of [0-9]+ programs leave the kernel whole"
                   (call-lisp "tests/run_kernel_programs.lisp"))
   (describe-suite "rp2040" 5 "^[0-9]+ of [0-9]+ checks hold"
                   (call-lisp "tests/boards/simulator/rp2040_tests.lisp"))
   (describe-suite "rp2040_bus" 5 "^[0-9]+ of [0-9]+ checks of the bus hold"
                   (call-lisp "tests/boards/simulator/rp2040_bus_tests.lisp"))
   (describe-suite "fault_in_the_port" 5 "^[0-9]+ of [0-9]+ places keep"
                   (call-lisp "tests/boards/simulator/fault_in_the_port_tests.lisp"))
   (describe-suite "cable" 5 "over the cable" (call-lisp "tests/run_cable.lisp"))
   (describe-suite "joined" 5 "^ok seed 1" (call-lisp "tests/run_joined.lisp"))
   (describe-suite "clocks" 5 "^ok" (call-lisp "tests/two_clocks.lisp"))
   (describe-suite "outside" 5 "^[0-9]+ of [0-9]+ checks hold"
                   (call-lisp "tests/boards/simulator/outside_tests.lisp"))
   (describe-suite "start" 2 "^[0-9]+ of [0-9]+ checks of the start"
                   (call-lisp "tests/boards/simulator/start_tests.lisp"))
   (describe-suite "on_a_board" 10 "^[0-9]+ of [0-9]+ parts hold"
                   (call-lisp "tests/running/on_a_board.lisp"))
   (describe-suite "microwave" 5 "^[0-9]+ of [0-9]+ claims about the microwave hold"
                   (call-lisp "tests/appliance/cook.lisp"))
   (describe-suite "usb_card" 5 "^[0-9]+ of [0-9]+ parts of the USB network card pass"
                   (call-lisp "tests/boards/usb_card/run.lisp"))))

(defun list-tool-suites ()
  (list
   (describe-suite "options" 5 "^[0-9]+ of [0-9]+ calls with options"
                   (call-lisp "tests/tools/options.lisp"))
   (describe-suite "explain" 10 "^[0-9]+ of [0-9]+ texts"
                   (call-lisp "tests/tools/explain/run.lisp"))
   (describe-suite "new" 5 "^[0-9]+ of [0-9]+ checks of ves new"
                   (call-lisp "tests/tools/new/run.lisp"))
   (describe-suite "show" 5 "^[0-9]+ of [0-9]+ checks of ves show"
                   (call-lisp "tests/tools/show/run.lisp"))
   (describe-suite "report_json" 5 "^[0-9]+ of [0-9]+ answers"
                   (call-lisp "tests/tools/report_json.lisp"))
   (describe-suite "helps" 5 "^[0-9]+ of [0-9]+ programs build"
                   (call-lisp "tests/tools/helps_as_code.lisp"))
   (describe-suite "guide" 5 "listings build" (call-lisp "tests/guide/run.lisp"))
   (describe-suite "archives" 5 " 0 failed" (call-lisp "tests/archives/run_archives.lisp"))
   (describe-suite "two_checks" 5 "^[0-9]+ of [0-9]+ tests"
                   (call-lisp "tests/tools/two_checks.lisp"))
   (describe-suite "ends" 5 "^[0-9]+ of [0-9]+ runs" (call-lisp "tests/tools/ends.lisp"))
   (describe-suite "run" 10 "^[0-9]+ of [0-9]+ parts hold"
                   (call-lisp "tests/running/run.lisp"))))

(defun list-format-suites ()
  (list (describe-suite "same_programs" 10 "programs are the same after ves fmt"
                        (call-lisp "tests/format/same_programs.lisp"))))

(defun describe-random-programs (name count)
  "Programs made at random, whose output the test works out for itself."
  (describe-suite name 5 "" (call-lisp (format nil "tests/tools/random/~A.lisp" name)
                                     "--count" count)))

(defun list-test-suites ()
  (list (describe-suite "ves_test" 10 "^[0-9]+ of [0-9]+ cases of ves test hold"
                        (call-lisp "tests/tools/test/run.lisp"))
        (describe-suite "base" 5 "^[0-9]+ of [0-9]+ checks of the base pass"
                        (call-lisp "lisp/tests/run_texts.lisp"))
        (describe-suite "market_feed" 5 "so Ves and C agree"
                        (call-lisp "tests/market_feed/compare.lisp" "1"))
        (describe-suite "market_card" 5 "^every answer of the card holds the bytes"
                        (call-lisp "tests/market_feed/card.lisp" "1"))
        (describe-suite "closed_names" 5 " 0 open to projects by mistake"
                        (call-lisp "tests/library/closed_names.lisp"))
        (describe-random-programs "cases_over_paths" "20")
        (describe-random-programs "loops_that_keep_numbers" "20")
        (describe-random-programs "tests_read_twice" "20")
        (describe-random-programs "values_between_rounds" "20")
        (describe-random-programs "indexes_behind_loops" "50")))

(defun list-machine-code-suites ()
  (list
   (describe-suite "journals" 10 "^wrong in all: 0" (call-lisp "tests/journals/run.lisp" "300"))
   (describe-suite "assembly" 15 "keep the reserved registers free"
                   (call-lisp "tests/run_assembly.lisp"))
   (describe-suite "counts" 5 "expressions take no more instructions than told"
                   (call-lisp "tests/run_counts.lisp"))
   (describe-suite "readers" 5 "instructions read back" (call-lisp "tests/readers/run.lisp"))
   (describe-suite "riscv_order" 5 "programs have every access in order"
                   (call-lisp "tests/riscv_order.lisp"))
   (describe-suite "boot_stage" 5 "^[0-9]+ of [0-9]+ things are right"
                   (call-lisp "tests/small_thumb/check_boot_stage.lisp"))
   (describe-suite "arm64_encodings" 5 "^[0-9]+ of [0-9]+ instructions are right"
                   (call-lisp "tests/arm64/encodings.lisp"))
   (describe-suite "arm64_effects" 5 "^[0-9]+ of [0-9]+ instructions are read right"
                   (call-lisp "tests/arm64/lane_effects.lisp"))
   (describe-suite "arm64_sums" 5 "^all sums are right"
                   (call-lisp "tests/arm64/list_sums.lisp"))
   (describe-suite "division" 5 ", 0 wrong$" (call-lisp "tests/division/run.lisp"))
   (describe-suite "floats" 5 "^[0-9]+ cases, 0 wrong"
                   (call-lisp "tests/float/run.lisp" "--count" "2000"))
   (describe-suite "secrets" 20 "places are clean$" (call-lisp "tests/secrets/run.lisp"))))

(defun list-counted-suite (name minutes wanted command variable)
  "A suite of the library that takes its count of cases from a variable."
  (describe-suite name minutes wanted command
                  :environment (list (cons variable "5000"))))

(defun list-numeric-suites ()
  (list
   (describe-suite "math" 20 "^[0-9]+ of [0-9]+ programs give the right results"
                   (call-lisp "tests/math/run.lisp" "--random" "5000"))
   (describe-suite "math_proof" 5 "build at the level Errors"
                   (call-lisp "tests/math/proof_public.lisp"))
   (describe-suite "math_kernels" 5 "functions build at the level Errors"
                   (call-lisp "tests/math/proof.lisp"))
   (describe-suite "math_fixed" 20 "^[0-9]+ of [0-9]+ runs give the right results"
                   (call-lisp "tests/math_fixed/run_fixed.lisp" "--random" "5000"))
   (list-counted-suite "text" 20 "runs have 0 wrong" (call-lisp "tests/text/run.lisp")
                       "COUNT")))

(defun list-library-suites ()
  (append
   (list
    (list-library-checks)
    (describe-suite "library_alone" 10 "modules stand alone"
                    (call-lisp "tests/library_alone/run.lisp"))
    (list-library-pages)
    (describe-suite "random" 10 "tests of Random hold"
                    (call-lisp "tests/random/run.lisp")))
   (list-numeric-suites)))

(defun list-crypto-suites (kinds minutes)
  (loop for kind in kinds
        collect (describe-suite (format nil "crypto_~A" kind)
                                minutes
                                ""
                                (call-lisp (format nil "tests/crypto/~A.lisp" kind)))))

(defun list-suites (group)
  "The suites of a group, or NIL if there is no such group."
  (cond
    ((string= group "quick") (list-quick-suites))
    ((string= group "reference") (list-reference-suites))
    ((string= group "processors") (list-processor-suites))
    ((string= group "devices") (append (list-device-suites) (list-machine-suites)))
    ((string= group "tools") (list-tool-suites))
    ((string= group "fmt") (list-format-suites))
    ((string= group "test") (list-test-suites))
    ((string= group "machine_code") (list-machine-code-suites))
    ((string= group "library") (list-library-suites))
    ((string= group "crypto")
     (list-crypto-suites '("run" "proofs" "refusals" "boards" "faults" "counts" "examples"
                           "updates" "erasing" "pico2_measure" "chips")
                         15))
    ;; These step through the machine code with several secrets, one emulated instruction at a time.
    ((string= group "secret_paths")
     (list-crypto-suites '("timing" "addresses" "residue") 40))))
