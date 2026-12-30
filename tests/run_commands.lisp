;;;; Runs ves from odd places: folders with spaces, none, read only, inside src, and misspelt words.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-commands
  (:use :cl :ves-base :ves-tests))

(in-package :run-commands)

(ves-loader:load-parts "lisp/command_projects" "lisp/checksum")

(defvar *compiler*)
(defvar *tally*)

(defun run-ves (words &key folder input)
  (run-program (cons *compiler* words) :folder folder :input input :join-errors t))

(defun read-printed (outcome)
  (string-right-trim '(#\Newline) (outcome-output outcome)))

(defun judge-outcome (name outcome code wanted)
  "Counts whether the exit code is right and the wanted part is printed."
  (let ((printed (read-printed outcome))
        (given (find-shell-code outcome)))
    (if (and (eql given code) (contains wanted printed))
        (count-good *tally*)
        (count-bad *tally* (format nil "~A: exit ~D, wanted ~D with ~S, got: ~A"
                                   name given code wanted (join-first-lines printed 3))))))

(defun expect (name code wanted words &key folder input)
  (judge-outcome name (run-ves words :folder folder :input input) code wanted))

(defun omits (name unwanted words)
  "The command ends well, prints something, and the unwanted part is nowhere in it."
  (let* ((outcome (run-ves words))
         (printed (read-printed outcome)))
    (if (and (has-succeeded outcome) (string/= printed "") (not (contains unwanted printed)))
        (count-good *tally*)
        (count-bad *tally* (format nil "~A: exit ~D, and ~S may not be there"
                                   name (find-shell-code outcome) unwanted)))))

(defun make-projects (work)
  (make-project (join-path work "a folder"))
  (make-loops (join-path work "loops") 20)
  (make-loops (join-path work "too many loops") 1400)
  (make-project (join-path work "a mistake")
                (replace-text *runs* "Log::info" "Log::imfo"))
  (make-project (join-path work "read only"))
  (make-limit (join-path work "a limit"))
  (make-folder (join-path work "empty")))

(defun write-unformatted (folder)
  "Files that the layout has to leave alone, in a build folder and a hidden one."
  (dolist (place '("build/copy/two.ves" ".kept/two.ves"))
    (write-text (join-path folder place) (format nil "twice(x: u8) = u16 -> x   *   2~%"))))

(defun make-many-files (folder)
  (loop for number from 1 to 4100
        do (write-text (join-path folder (format nil "file_~D.ves" number)) "")))

(defun check-folders (work)
  (let ((spaced (join-path work "a folder")))
    (expect "a folder with a space" 0 "functions of" (list spaced))
    (expect "run" 0 "it runs" (list "run" spaced))
    (expect "where the program is" 0 (format nil "Made ~A/build/program" spaced)
            (list "build" spaced))
    (expect "a limit that check leaves out" 0
            "1 limit on time, stack or size is tested by ves build only"
            (list "check" (join-path work "a limit")))
    (expect "nothing to lay out" 1 "there is no .ves file at"
            (list "fmt" (join-path work "empty")))

    (write-unformatted spaced)
    (expect "layout beside a build folder" 0 "" (list "fmt" "--check" spaced))

    (make-many-files (join-path work "many files"))
    (expect "more files than there is room for" 1
            "more files than the compiler has room for, which is 4096"
            (list "fmt" "--check" (join-path work "many files")))
    (expect "a slash at the end" 0 "functions of"
            (list "check" (format nil "~A/" spaced)))))

(defparameter *flash-project*
  "flash: Region = Region { start = 0x0800_0000, size = 64KiB }

build: Project = Project { entry = \"src/main.ves\", target = LinuxX86_64, proof = Errors }
")

(defparameter *journal*
  "type Settings: journal in flash version ~D {
    limit: u16 = 800
    ~A
}

reactor Main {
    owns storage: Region = flash

    on start {
        settings = Settings::recover(storage)
        Log::info(\"{settings.limit}\")
        Linux::exit(0)
    }
}
")

(defparameter *migration*
  "migrate from 1 {
        old limit: u16
    }")

(defparameter *files-with-a-version*
  '("editors/vscode/package.json"
    "editors/tree-sitter-ves/package.json"
    "editors/tree-sitter-ves/tree-sitter.json"))

(defparameter *tree* (join-path (directory-namestring *load-truename*) ".."))

(defun read-version ()
  "The number that the compiler prints, such as 0.5.1."
  (string-right-trim "," (second (split-words (read-printed (run-ves (list "version")))))))

(defun check-versions (work)
  "The files for editors and the part of the compiler name the version that it prints."
  (declare (ignore work))

  (let ((part (read-text (join-path *tree* "core/part.txt"))))
    (if (string= part (format nil "ves ~A~%" (read-version)))
        (count-good *tally*)
        (count-bad *tally* (format nil "core/part.txt holds ~A" part))))

  (let ((wanted (format nil "\"version\": ~S" (read-version))))
    (dolist (file *files-with-a-version*)
      (if (contains wanted (read-text (join-path *tree* file)))
          (count-good *tally*)
          (count-bad *tally* (format nil "~A does not hold ~A" file wanted))))))

(defun check-words (work)
  (let ((spaced (join-path work "a folder"))
        (version (format nil "ves 0.5.1, build ~(~8,'0X~)"
                         (compute-checksum (read-bytes *compiler*)))))
    (dolist (row '(("check" 1) ("build" 1) ("report" 1) ("run" 1) ("debug" 1) ("translate" 2)))
      (destructuring-bind (command code) row
        (expect (format nil "~A with no folder" command) code
                (format nil "There is no file and no folder at ~A/none." work)
                (list command (join-path work "none")))))
    (expect "test with no folder" 2 "There is no file and no folder at none." (list "test" "none")
            :folder "/")
    (expect "a board that is none in front of the folder" 1 "the library has no board Nope."
            (list "build" "--board" "Nope" spaced))
    (expect "serve without an editor" 1 "the input ended before an editor said hello"
            (list "serve") :input "plain text")
    (expect "a misspelt command" 1
            "there is no command bild, and no folder of that name. Did you mean build?"
            (list "bild"))
    (expect "a word that is near no command" 1
            "there is no folder nowhere_at_all. ves help lists the commands."
            (list "nowhere_at_all"))
    (expect "a word in front of the folder" 1 (format nil "there is no place here for ~A" spaced)
            (list "check" "all" spaced))
    (expect "version" 0 version (list "version"))
    (expect "--version" 0 "ves 0.5.1, build " (list "--version"))
    (expect "a file in place of its project" 0 "functions of"
            (list "check" (join-path spaced "src/main.ves")))
    (expect "a file of a project that is wrong" 1 "V0201"
            (list "build" (join-path work "a mistake/src/main.ves")))))

(defun check-lines (work)
  "What a program reads from lines that are whole, cut or missing."
  (let* ((folder (join-path work "lines"))
         (program (join-path folder "build/program"))
         (end (string #\Newline))
         (return-end (coerce (list #\Return #\Newline) 'string)))
    (make-project folder *lines*)
    (run-ves (list folder))

    (flet ((expect-lines (name wanted &rest pieces)
             (judge-outcome name
                            (run-program (list program)
                                         :input (join-texts pieces)
                                         :join-errors t)
                            0
                            wanted)))
      (expect-lines "two lines" "1 3 1 21 3" "Ada" end "21" end)
      (expect-lines "a last line with no end" "1 3 1 21 3" "Ada" return-end "21")
      (expect-lines "a line that is too long" "2 8 1 21 3" "Ada and Grace" end "21" end)
      (expect-lines "an empty line and nothing behind it" "1 0 3 0 3" end)
      (expect-lines "no line" "3 0 3 0 3"))))

(defun check-new (work)
  (let ((folder (make-folder (join-path work "new"))))
    (expect "a board in small letters" 0 "a blinking light for Pico2"
            (list "new" "blinky" "pico2") :folder folder)
    (expect "a board that is none" 1 "there is no board of that name"
            (list "new" "other" "pico9") :folder folder)))

(defun check-show (work)
  (let ((checks (join-path work "checks")))
    (expect "a planned command" 1 "the command import is not built yet" (list "import" "x.svd"))
    (expect "show with an unknown name" 1 "no function is called nosuch"
            (list "show" (join-path work "a folder") "nosuch"))

    (make-project checks *checks*)
    (expect "an open check takes a table" 0 "= static"
            (list "show" "ir" checks "--function" "open_check" "--passes"))
    (omits "a secret check takes no table" "= static"
           (list "show" "ir" checks "--function" "secret_check" "--passes"))
    (expect "passes of a tree" 1 "--passes stands with ir alone"
            (list "show" "ast" checks "--function" "open_check" "--passes"))
    (expect "--help" 0 "ves check FOLDER" (list "--help"))
    (expect "help with a command" 0 "ves check FOLDER" (list "help" "check"))
    (expect "help with no command" 1 "there is no command nothingxyz. ves help lists"
            (list "help" "nothingxyz"))
    (expect "help with a misspelt command" 1 "no command chek. Did you mean check?"
            (list "help" "chek"))
    (expect "help" 0 "ves check FOLDER" (list "help"))))

(defun check-counts (work)
  (let ((mistake (join-path work "a mistake")))
    (expect "loops with a result" 0 "functions of" (list (join-path work "loops")))
    (expect "too many loops with a result" 1 "V0117" (list (join-path work "too many loops")))
    (expect "a mistake" 1 "V0201" (list "check" mistake))

    (if (contains "functions of" (read-printed (run-ves (list "check" mistake))))
        (count-bad *tally* "no count after a mistake: the functions are counted")
        (count-good *tally*))

    (expect "an empty folder" 1 "V1609" (list (join-path work "empty")))))

(defun check-inside (work)
  (let* ((spaced (join-path work "a folder"))
         (source (join-path spaced "src")))
    (expect "check from src" 0 "functions of" (list "check") :folder source)
    (expect "build from src" 0 "functions of" (list "build") :folder source)
    (expect "run from src" 0 "it runs" (list "run") :folder source)
    (expect "a dot" 0 "it runs" (list "run" ".") :folder spaced)))

(defun check-read-only (work)
  "Root may write anywhere, so it can't try this."
  (let ((folder (join-path work "read only")))
    (unless (zerop (sb-posix:getuid))
      (sb-posix:chmod folder #o555)
      (unwind-protect
           (expect "a read only folder" 1 (format nil "can't write ~A/build/program" folder)
                   (list folder))
        (sb-posix:chmod folder #o755)))))

(defun check-small-room (work)
  (loop with start = (project-path "tests/tools/start_oddly.lisp")
        for (name way wanted) in '(("a stack of 1 MB" "small-stack" "ves needs a stack of 8 MB")
                                   ("2 GB of addresses" "small-space" "MB of address space"))
        do (judge-outcome name
                          (run-program (list "sbcl" "--script" start way "--"
                                             *compiler* "check" (join-path work "a folder"))
                                       :join-errors t)
                          1
                          wanted)))

(defun write-journal (folder source)
  (make-project folder source)
  (write-text (join-path folder "build.ves") *flash-project*))

(defun check-journals (work)
  "The fields go to journals.txt once, and the next version is held to them."
  (let ((folder (join-path work "a journal")))
    (write-journal folder (format nil *journal* 1 "fan: u8 = 3"))
    (expect "the first fields" 0 "Settings 1 is in journals.txt with 2 fields."
            (list "journals" folder))
    (expect "the same fields again" 0 "journals.txt holds the fields of every journal."
            (list "journals" folder))
    (write-journal folder (format nil *journal* 1 "fan: u16 = 3"))
    (expect "a field with another type" 1 "fan was u8 in version 1 of Settings"
            (list "journals" folder))
    (write-journal folder (format nil *journal* 2 *migration*))
    (expect "a field that is gone" 1 "fan is a field of version 1 of Settings"
            (list "check" folder))
    (expect "a program without a journal" 0 "This program has no journal."
            (list "journals" (join-path work "a folder")))))

(defparameter *energy-project* "flash: Region = Region { start = 0x0800_0000, size = 1MiB }

sram: Region = Region { start = 0x2000_0000, size = 112KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = FeatherF405,
    regions = [flash, sram],
    proof = Errors,
    energy = \"measured.energy\",
}
")

(defparameter *energy-program* "reactor Main {
    var count: u32 = 0

    on every 10ms {
        count = count +% 1
        Log::info(\"{count}\")
    }

    on every 1ms {
        count = count +% 1
    }
}
")

(defun check-energy (work)
  "The page names each reaction, also one with no figure, and a file for another clock."
  (let ((folder (join-path work "energy"))
        (measured (read-text (join-path *tree* "boards/stm32f405.energy"))))
    (make-project folder *energy-program*)
    (write-text (join-path folder "build.ves") *energy-project*)
    (write-text (join-path folder "measured.energy") measured)
    (expect "the energy of a reaction" 0 "uJ  Main on every 1ms" (list "report" folder))
    (expect "a reaction without a figure" 0
            "unknown  Main on every 10ms, since its cycles are unknown"
            (list "report" folder))
    (write-text (join-path folder "measured.energy")
                (replace-text measured "16_000_000" "84_000_000"))
    (expect "a file for another clock" 0
            "the energy file measures at 84000 kHz, and the project runs at 16000 kHz"
            (list "report" folder))))

(defun main ()
  (with-work-folder (work)
    (let ((*compiler* (find-compiler))
          (*tally* (make-tally)))
      (make-projects work)

      (dolist (check (list #'check-folders #'check-words #'check-versions #'check-lines #'check-new
                           #'check-show #'check-counts #'check-inside #'check-read-only
                           #'check-small-room #'check-journals #'check-energy))
        (funcall check work))

      (report-tally *tally* "commands answer as they should"))))

(run-driver #'main :about "Runs ves from odd places.")
