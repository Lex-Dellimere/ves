;;;; Small projects with tests, each in a folder under cases/ beside the text that ves test has to
;;;; print. Each runs on two processors and with three levels of proof.

(defpackage :cases
  (:use :cl :ves-base :test-projects)
  (:export #:list-case-runs #:name-case-run #:check-case-run #:make-case-project))

(in-package :cases)

(defparameter *folder* (join-path (this-folder) "cases"))

(defparameter *cases*
  '(("all_right" 0)
    ("one_false" 1)
    ("a_word_chooses" 0 "four")
    ("a_word_of_the_module" 0 "Store")
    ("a_word_that_nothing_has" 1 "nine")
    ("no_tests" 1)
    ("a_place_with_no_proof" 1)
    ("a_test_with_no_end" 1 "--time" "1")
    ("words_test_and_Test_are_free" 0)
    ("helpers_are_no_tests" 0)
    ("two_modules" 0)
    ("forty_tests" 1 "number_3")
    ("an_error_in_a_test" 2)
    ("much_output" 1)
    ("memory_is_given_and_fresh" 0)
    ("capabilities_are_given" 1)
    ("a_helper_that_is_called_is_no_test" 0)
    ("drawn_values_that_hold" 0 "--time" "1" "--seed" "7")
    ("a_name_that_the_library_has_too" 0 "--time" "1" "--seed" "7")
    ("a_rule_of_a_test" 0 "--time" "1" "--seed" "7")
    ("a_rule_that_nothing_keeps" 1 "--time" "1" "--seed" "7")
    ("a_small_example" 1 "--seed" "7")
    ("both_sides_of_a_comparison" 1 "--seed" "7")
    ("both_sides_of_drawn_values" 1 "--seed" "7")
    ("sides_that_no_log_shows" 1)
    ("tests_reach_what_their_module_hides" 0)
    ("tests_of_another_module_do_not" 2)
    ("tests_with_a_name_that_is_longer_do_not" 2)
    ("a_module_of_tests_reaches_no_part_of_the_library" 2)
    ("a_small_example_below_zero" 1 "--seed" "7")
    ("a_small_example_of_a_fault" 1 "--seed" "7")
    ("drawn_values_that_break" 1 "--seed" "7")
    ("drawn_values_of_a_fault" 1 "--seed" "7")
    ("drawn_values_of_a_hang" 1 "--seed" "7" "--time" "1")
    ("drawn_values_and_memory" 1 "--seed" "7")
    ("a_rule_beside_drawn_memory" 0 "--seed" "7")
    ("a_mistake_in_the_first_call" 1 "--seed" "7")
    ("a_mistake_in_the_first_call_with_memory" 1 "--seed" "7")
    ("a_journal_that_loses_its_power" 1 "--seed" "7")
    ("a_region_that_is_not_there" 2)
    ("drawn_lists_with_a_name" 0 "--seed" "7")
    ("lists_with_a_name_are_shown" 1 "--seed" "7")
    ("drawn_values_of_many_types" 1 "--seed" "7")
    ("a_type_that_cannot_be_drawn" 2)
    ("what_nobody_asked_for_is_not_built" 0 "Store")
    ("a_wrong_option" 2 "--time" "soon"))
  "The folder, the exit code, and the words behind the project.")

(defparameter *slow-cases* '("a_test_with_no_end" "much_output" "drawn_values_of_a_hang")
  "They run with one level of proof.")

(defparameter *other-builds* '(("a_journal_that_loses_its_power" . "build_with_flash.ves")))

(defstruct run
  case
  target
  level)

(defun name-case-run (run)
  (format nil "~A for ~A with ~A" (first (run-case run)) (run-target run) (run-level run)))

(defun list-levels (name)
  (if (member name *slow-cases* :test #'string=)
      '("Errors")
      '("Errors" "Flow" "Contracts")))

(defun list-case-runs ()
  (loop for case in *cases*
        append (loop for target in '("LinuxX86_64" "LinuxThumb")
                     append (loop for level in (list-levels (first case))
                                  collect (make-run :case case :target target :level level)))))

(defun make-case-project (folder name &rest options)
  "The options are those of write-base-project."
  (let ((build (cdr (assoc name *other-builds* :test #'string=))))
    (apply #'write-base-project folder options)
    (copy-folder (join-path *folder* name) folder :except '("wanted.txt"))

    (when build
      (write-files folder "build.ves" (read-source build)))))

(defun check-case-run (run)
  "A fault says what is wrong."
  (destructuring-bind (name code . words) (run-case run)
    (with-work-folder (folder)
      (make-case-project folder name :target (run-target run) :level (run-level run))

      (let ((answer (apply #'run-test folder words)))
        (check-answer answer code (read-text (join-path *folder* name "wanted.txt")))

        (when (string= name "a_test_with_no_end")
          (check-time answer 1))))))
