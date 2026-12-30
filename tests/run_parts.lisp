;;;; Installs ves and its tools as two parts, and tries how ves hands a command to ves-tools.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-parts
  (:use :cl :ves-base :ves-tests))

(in-package :run-parts)

(defvar *tally*)

(defparameter *folders* '("boards" "chips" "core" "explanations" "stdlib" "targets" "templates"))

(defparameter *words-of-tools*
  '("run" "put" "listen" "test" "debug" "live" "trace" "replay" "fmt" "serve" "show" "value"
    "translate"))

(defparameter *settings*
  "build: Project = Project {
    entry = \"src/main.ves\",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Flow,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")

(defparameter *hello* (format nil "{\"id\":1,\"method\":\"hello\",\"params\":{}}~%"))

(defun make-project (folder code)
  "A program that ends at once with this code."
  (write-text (join-path folder "build.ves") *settings*)
  (write-text (join-path folder "src/main.ves")
              (format nil "reactor Main {~%    on start {~%        Linux::exit(~D)~%    }~%}~%"
                      code)))

(defun install-ves (root)
  "The parts Ves and library, without the tools."
  (dolist (name *folders*)
    (copy-folder (project-path name) (join-path root name)))

  (copy-file (find-compiler) (join-path root "bin/ves")))

(defun install-tools (root &key (needed "0.5"))
  (copy-file (find-compiler) (join-path root "bin/ves-tools"))
  (write-text (join-path root "bin/ves-tools.txt")
              (format nil "tools 0.5.7 needs ves ~A~%" needed)))

(defun expect (name program words code wanted &key input folder)
  "Counts whether the exit code is right and the wanted part is printed."
  (let ((outcome (run-program (cons program words)
                              :input (or input "")
                              :folder folder
                              :join-errors t
                              :seconds 60)))
    (if (and (eql (find-shell-code outcome) code) (contains wanted (outcome-output outcome)))
        (count-good *tally*)
        (count-bad *tally* (format nil "~A: exit ~D, wanted ~D with ~S, got: ~A"
                                   name (find-shell-code outcome) code wanted
                                   (join-first-lines (outcome-output outcome) 3))))))

(defun check-without-tools (ves project)
  (expect "check needs no tools" ves (list "check" project) 0 "functions of")
  (expect "build needs no tools" ves (list "build" project) 0 "Made ")
  (expect "explain needs no tools" ves '("explain" "V0201") 0 "")
  (expect "help needs no tools" ves '("help") 0 "ves serve")
  (expect "version needs no tools" ves '("version") 0 "ves ")

  (dolist (word *words-of-tools*)
    (expect word ves (list word) 1
            (format nil "ves ~A belongs to the tools, which are not installed. ~
                         Run ves-setup again to add them."
                    word))))

(defun check-new (ves work name advice)
  "Ves new names a command that the installed parts have."
  (expect (format nil "new ~A" name) ves (list "new" name) 0
          (format nil "    cd ~A~%    ~A" name advice)
          :folder work))

(defun check-with-tools (ves tools project)
  (expect "run" ves (list "run" project) 0 "")
  (expect "the same from ves-tools" tools (list "run" project) 0 "")
  (expect "fmt with input" ves '("fmt" "-") 0 "type Small: u8"
          :input (format nil "type  Small:  u8~%"))
  (expect "live with input" ves '("live") 0 "\"service\":\"ves live\""
          :input *hello*)
  (expect "a file that is not laid out" ves '("fmt" "--check" "/none") 1 "/none"))

(defun check-exit-code (ves work)
  "The code of the program comes back through both."
  (let ((project (join-path work "ends with 7")))
    (make-project project 7)
    (expect "the exit code" ves (list "run" project) 7 "")))

(defun check-link (root work)
  "Ves is started through a link, as from /usr/bin."
  (let ((link (join-path work "linked")))
    (sb-posix:symlink (join-path root "bin/ves") link)
    (expect "through a link" link '("live") 0 "\"service\":\"ves live\""
            :input *hello*)))

(defun check-parts-that-do-not-fit (root ves tools project)
  (loop for (needed advice) in '(("0.6" "Update ves.") ("0.4" "Update that part.")
                                 ("1.5" "Update ves.") ("0.50" "Update ves."))
        for words = (format nil "tools 0.5.7 needs ves ~A, and the installed one is ves 0.5"
                            needed)
        do (install-tools root :needed needed)
           (expect needed ves '("live") 1 words)
           (expect needed ves '("live") 1 advice)
           (expect (format nil "~A from ves-tools" needed) tools '("live") 1 advice)
           (expect "check still works" ves (list "check" project) 0 "functions of"))

  (install-tools root :needed "0.5.9")
  (expect "a last number is no reason" ves '("live") 0 "")
  (delete-file (join-path root "bin/ves-tools.txt"))
  (expect "tools without their file" ves '("live") 1 "Update that part."))

(defun check-the-library (root ves project)
  (let ((file (join-path root "stdlib/part.txt")))
    (make-folder (join-path root "stdlib"))
    (write-text file (format nil "stdlib 0.6.1 needs ves 0.6~%"))
    (expect "a library for a later ves" ves (list "check" project) 1
            "stdlib 0.6.1 needs ves 0.6, and the installed one is ves 0.5")
    (write-text file (format nil "stdlib 0.5.4 needs ves 0.5~%"))
    (expect "a library that fits" ves (list "check" project) 0 "functions of")
    (expect "the parts" ves '("version") 0 "stdlib 0.5.4")))

(defun check-own-parts ()
  "The files of this tree name numbers that fit."
  (let ((own (read-text (project-path "core/part.txt")))
        (tools (read-text (project-path "tools/part.txt"))))
    (if (and (eql (search "ves 0.5." own) 0) (eql (search "tools 0.5." tools) 0)
             (contains "needs ves 0.5" tools))
        (count-good *tally*)
        (count-bad *tally* "the parts of this tree don't fit"))))

(defun check-parts (work)
  (let* ((root (join-path work "an install"))
         (ves (join-path root "bin/ves"))
         (tools (join-path root "bin/ves-tools"))
         (project (join-path work "a project")))
    (install-ves root)
    (make-project project 0)
    (check-own-parts)
    (check-without-tools ves project)
    (check-new ves work "first" "ves build")
    (install-tools root)
    (check-new ves work "second" "ves run")
    (check-with-tools ves tools project)
    (check-exit-code ves work)
    (check-link root work)
    (check-parts-that-do-not-fit root ves tools project)
    (check-the-library root ves project)))

(defun main ()
  (with-work-folder (work)
    (let ((*tally* (make-tally)))
      (check-parts work)
      (report-tally *tally* "tries of the parts hold"))))

(run-driver #'main :about "Tries ves and ves-tools as two installed parts. VES names the compiler.")
