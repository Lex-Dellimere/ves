;;;; Loads the tests that look for secrets, and the table of them.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(require :sb-bsd-sockets)
(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "../programs/random/shared/more_random"
                       "../programs/random/shared/word_model"
                       "../programs/random/shared/routines"
                       "parts/remote_core" "parts/user_core" "parts/rests" "parts/traces"
                       "parts/boards"
                       "parts/secret_projects" "parts/linux_programs" "parts/changed_compilers"
                       "parts/seeds" "parts/refusal_messages" "parts/nested_types"
                       "parts/ending_programs"
                       "parts/riscv/expansion" "parts/riscv/memory" "parts/riscv/image"
                       "parts/riscv/machine"
                       "record" "sweep" "jump" "ring" "refusals" "walk" "memory" "timing_bit"
                       "residue" "nested" "ends" "secret_paths" "buffers" "tests")
