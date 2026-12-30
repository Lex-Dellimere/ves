;;;; Tests files on a card: sbcl --script tests/run_files.lisp [test ...] [--seed N] [--rounds N]
;;;; VES names the compiler, TARGET a Linux target, and RUN the command in front of its program.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "fat/base/package" "fat/base/bytes" "fat/base/programs"
                       "fat/volumes/shape" "fat/volumes/entries" "fat/volumes/tree"
                       "fat/volumes/images"
                       "fat/base/tool" "fat/base/compare" "fat/base/changes"
                       "fat/cases/shapes" "fat/cases/formats" "fat/cases/folders"
                       "fat/cases/power" "fat/cases/damage" "fat/cases/traps"
                       "fat/machines/qemu_card" "fat/cases/driver" "fat/cases/disk"
                       "fat/cases/boot"
                       "fat/machines/kernel" "fat/cases/linux" "fat/cases/board"
                       "fat/tests")

(ves-base:run-driver #'card-tests:run-tests
                     :about "Tests stdlib/fat and stdlib/sd_card against the programs of others."
                     :words (format nil "shapes, formats, folders, power, damage, traps, ~
                                         driver, disk, boot, linux or board")
                     :options '(("--seed N" :whole 1 "another seed gives other random work")
                                ("--rounds N" :whole nil "how much random work and damage")
                                ("--jobs N" :whole 3 "how many tests run at a time")))
