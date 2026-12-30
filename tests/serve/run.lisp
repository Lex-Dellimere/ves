;;;; Tests ves serve: sbcl --script tests/serve/run.lisp [part of a name ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "../live/checks" "../live/parts" "../live/processes"
                       "text_places" "editor" "workspace" "recorded_steps" "fixes" "colours"
                       "selections" "stopped_checks" "test_programs" "offers" "vendor"
                       "told_modules"
                       "session_tests" "message_tests" "figure_tests" "fix_tests" "beginner_tests"
                       "question_tests" "layout_tests" "move_tests" "rename_tests"
                       "command_tests" "project_tests" "tip_tests" "window_tests"
                       "held_tests" "opening_tests" "search_tests" "other_file_tests" "watch_tests"
                       "c_block_tests" "claim_tests" "graph_tests" "shared_type_tests"
                       "type_layout_tests" "layout_word_tests" "own_board_tests"
                       "writing_tests" "description_tests"
                       "frame_tests" "frame_offer_tests" "call_help_tests"
                       "header_tests" "mended_text_tests" "broken_line_tests"
                       "random_edit_tests" "large_project_tests")

(defun main (&key words)
  (parts:run-parts '(:session-tests :message-tests :figure-tests :fix-tests :beginner-tests
                     :question-tests :layout-tests :move-tests :rename-tests
                     :command-tests :project-tests :tip-tests :window-tests
                     :held-tests :opening-tests :search-tests :other-file-tests :watch-tests
                     :c-block-tests :claim-tests :graph-tests :shared-type-tests
                     :type-layout-tests :layout-word-tests :own-board-tests
                     :writing-tests :description-tests
                     :frame-tests :frame-offer-tests :call-help-tests
                     :header-tests :mended-text-tests :broken-line-tests
                     :random-edit-tests :large-project-tests)
                   words))

(ves-base:run-driver #'main
                     :about "Tests ves serve. VES names the compiler."
                     :words "parts of the names of the tests to run, or none for all")
