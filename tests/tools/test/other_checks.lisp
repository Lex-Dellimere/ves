;;;; Tests of ves test that need more than one command or a project of another kind.

(defpackage :other-checks
  (:use :cl :ves-base :checks :test-projects)
  (:import-from :cases #:make-case-project)
  (:export #:*other-checks*))

(in-package :other-checks)

(defparameter *other-checks*
  '(no-error-in-a-made-file planted-faults planted-faults-are-noticed planted-in-no-module
    planted-refusals planted-refusals-are-noticed a-board-project a-part-of-the-board
    a-build-leaves-tests-out a-program-uses-no-tests tests-use-other-tests
    a-check-looks-at-tests)
  "Functions of an empty folder.")

(defun join-rows (&rest rows)
  (format nil "~{~A~%~}" rows))

(defun no-error-in-a-made-file (folder)
  (make-case-project folder "a_type_that_cannot_be_drawn")

  (let ((answer (run-test folder)))
    (check-answer answer 2 "")
    (check-that "the answer names no made file"
                (not (contains "build/tests.ves" (answer-text answer))))))

;;; Planted faults

(defparameter *a-large-one-is-cut*
  (join-rows "    a_large_one_is_cut() = bool -> Store::cut(9) == 5"))

(defparameter *each-is-cut*
  (join-rows "    each_is_cut(n: u8) = bool -> Store::cut(n) == min([n, 5])"))

(defparameter *half-of-eight*
  (join-rows "    the_half_of_eight_is_four() = bool -> when Store::half(8) {"
             "        Some(held) -> held == 4"
             "        Nothing -> false"
             "    }"))

(defparameter *half-of-seven*
  (join-rows ""
             "    seven_has_no_half() = bool -> when Store::half(7) {"
             "        Some(_) -> false"
             "        Nothing -> true"
             "    }"))

(defun plant (folder store functions &rest words)
  "The answer of ves test with --plant for a module Store and its tests."
  (write-base-project folder :store store)
  (write-files folder "src/store/tests.ves"
               (apply #'write-tests "Store::Tests" "Store" functions))

  (apply #'run-test folder "--plant" words))

(defun planted-faults (folder)
  (check-answer (plant folder "planted.ves" (list *a-large-one-is-cut*))
                1
                (read-source "planted_wanted.txt")))

(defun planted-faults-are-noticed (folder)
  (let ((answer (plant folder "planted.ves" (list *each-is-cut*) "--seed" "3" "--time" "1")))
    (check-answer (cut-to "1 test, " answer) 1 (read-source "planted_noticed_wanted.txt"))
    (check-time answer 1)))

(defun planted-in-no-module (folder)
  (let ((answer (plant folder "planted.ves" (list *each-is-cut*)
                       "--in" "Nowhere" "--seed" "3" "--time" "1"))
        (blank (format nil "~%~%")))
    (check-answer (cut-to blank answer :from-end t)
                  0
                  (format nil "~A0 changes, 0 noticed by a test, 0 stopped by the build, 0 missed, "
                          blank))))

(defun planted-refusals (folder)
  (check-answer (cut-to "1 test, " (plant folder "refusals.ves" (list *half-of-eight*)))
                1
                (read-source "refusals_wanted.txt")))

(defun planted-refusals-are-noticed (folder)
  (let ((answer (plant folder "refusals.ves" (list *half-of-eight* *half-of-seven*)))
        (blank (format nil "~%~%")))
    (check-answer (cut-to blank answer :from-end t)
                  0
                  (format nil "~A10 changes, 8 noticed by a test, 2 stopped by the build, ~
                               0 missed, "
                          blank))))

;;; A board

(defparameter *board-main*
  (join-rows "use Pattern"
             ""
             "reactor Main {"
             "    owns led: Pin = Board::led"
             "    var round: u32 = 0"
             ""
             "    on every 500ms {"
             "        Pattern::show(led, round)"
             "        round = round +% 1"
             "    }"
             "}"))

(defun write-board-project (folder &rest test-rows)
  (write-files folder
               "build.ves" (read-source "build_pico.ves")
               "src/main.ves" *board-main*
               "src/pattern.ves" (read-source "pattern.ves")
               "src/pattern/tests.ves" (write-tests "Pattern::Tests" "Pattern"
                                                    (apply #'join-rows test-rows))))

(defun a-board-project (folder)
  "Its tests run on this computer."
  (write-board-project folder "    the_third_is_off() = bool -> not Pattern::is_on(3)")
  (check-answer (run-test folder) 0
                (join-rows "right  the third is off" "" "1 test, none wrong, 0.0 s"))
  (check-answer (run-ves "build" folder) 0 ""))

(defun a-part-of-the-board (folder)
  (write-board-project folder
                       "    the_third_is_off() = bool {"
                       "        Pattern::show(Board::led, 3)"
                       "        true"
                       "    }")

  (let ((answer (run-test folder)))
    (check-answer answer 2 "error[V0201]: GPIO is no module")
    (check-parts (answer-text answer) "These tests run on this computer")))

;;; What a build does with tests

(defun a-build-leaves-tests-out (folder)
  (make-case-project folder "one_false")
  (check-answer (run-ves "build" folder) 0 "")
  (check-same "what the program prints"
              (outcome-output (run-program (list (join-path folder "build/program")) :seconds 10))
              "7"))

(defun a-program-uses-no-tests (folder)
  (make-case-project folder "one_false")
  (write-files folder "src/main.ves"
               (format nil "use Store::Tests~%~%~A" (read-source "main.ves")))
  (check-answer (run-ves "build" folder)
                1
                (read-source "use_of_tests_wanted.txt")))

(defun tests-use-other-tests (folder)
  (write-base-project folder)
  (write-files folder
               "src/other/tests.ves"
               (write-tests "Other::Tests" "Store::Tests"
                            (join-rows "    four_is_first() = bool -> Tests::first_is(4)"))
               "src/store/tests.ves"
               (write-tests "Store::Tests" "Store"
                            (join-rows
                             "    first_is(wanted: u8) = bool -> Store::at(0) == wanted $ {"
                             "        public"
                             "    }")))
  (check-answer (run-test folder "Other") 0
                (join-rows "right  four is first" "" "1 test, none wrong, 0.0 s")))

(defun a-check-looks-at-tests (folder)
  "A build does not."
  (make-case-project folder "an_error_in_a_test")
  (check-answer (run-ves "build" folder) 0 "")
  (check-answer (run-ves "check" folder) 1 "error[V05"))
