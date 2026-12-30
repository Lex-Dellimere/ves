;;;; Tests the rights of the files that a program writes, under several masks and on each target.

;; The words are targets. VES is the compiler. The mask belongs to the whole process, so the
;; programs run one after another.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-rights
  (:use :cl :ves-base :ves-tests))

(in-package :run-rights)

(defparameter *targets*
  '("LinuxX86_64" "LinuxArm64" "LinuxThumb" "LinuxRISCV32" "LinuxRISCV64"))

(defstruct example
  action mask before wanted)

(defparameter *examples*
  (loop for (action mask before wanted) in
        '(("write" #o022 nil #o644) ("write" #o077 nil #o600) ("write" #o027 nil #o640)
          ("write" #o002 nil #o664)
          ("write" #o022 #o600 #o600) ("write" #o077 #o644 #o644) ("write" #o022 #o400 #o400)
          ("write" #o022 #o755 #o755)
          ("program" #o022 nil #o755) ("program" #o077 nil #o700) ("program" #o027 nil #o750)
          ("program" #o022 #o600 #o700) ("program" #o022 #o640 #o750)
          ("replace" #o022 nil #o644) ("replace" #o077 nil #o600)
          ("replace" #o022 #o600 #o600) ("replace" #o022 #o664 #o664)
          ("replace" #o077 #o644 #o644)
          ("create" #o022 nil #o644) ("create" #o077 nil #o600) ("create" #o022 #o600 #o600)
          ("folder" #o022 nil #o755) ("folder" #o077 nil #o700))
        collect (make-example :action action :mask mask :before before :wanted wanted)))

(defun name-example (example)
  (format nil "~A with mask ~3,'0O~@[ over ~3,'0O~]"
          (example-action example)
          (example-mask example)
          (example-before example)))

(defun is-folder-example (example)
  (equal (example-action example) "folder"))

(defun prepare-place (example place)
  "Puts the file of before at the place, if the example has one."
  (when (example-before example)
    (write-text place "a longer text of before")
    (sb-posix:chmod place (example-before example))))

(defun run-under-mask (words mask)
  (let ((usual (sb-posix:umask mask)))
    (unwind-protect (run-program words :seconds 20)
      (sb-posix:umask usual))))

(defun read-rights (place)
  (logand #o777 (sb-posix:stat-mode (sb-posix:stat place))))

(defun has-contents (place)
  (sb-posix:chmod place #o600)

  (equal (read-text place) "hello"))

(defun judge-place (example place)
  "NIL, or what is wrong with the file."
  (unless (or (is-file place) (is-folder place))
    (return-from judge-place "nothing is there"))

  (let ((rights (read-rights place)))
    (cond ((/= rights (example-wanted example))
           (format nil "the rights are ~3,'0O and should be ~3,'0O"
                   rights
                   (example-wanted example)))
          ((is-folder-example example) nil)
          ((not (has-contents place)) "the contents are wrong"))))

(defun clear-place (place)
  (cond ((is-folder place) (delete-folder place))
        ((is-file place) (delete-path place))))

(defun judge-example (example words work)
  "NIL, or what is wrong."
  (let ((place (join-path work "place")))
    (clear-place place)
    (prepare-place example place)

    (let ((outcome (run-under-mask (append words (list (example-action example) place))
                                   (example-mask example))))
      (if (has-succeeded outcome)
          (judge-place example place)
          (format nil "the program ends with ~A" (outcome-code outcome))))))

(defun build-for-target (compiler target work)
  "The words that start the program."
  (let ((folder (join-path work target)))
    (copy-folder (project-path "tests/rights") folder)
    (replace-in-file (join-path folder "build.ves") "LinuxX86_64" target)

    (let ((built (build-project compiler folder)))
      (unless (has-succeeded built)
        (error "~A does not build: ~A~A"
               target
               (outcome-output built)
               (outcome-errors built))))

    (append (find-emulator target) (list (join-path folder "build/program")))))

(defun judge-target (compiler target work tally)
  (let ((words (build-for-target compiler target work)))
    (dolist (example *examples*)
      (let ((fault (judge-example example words work)))
        (if fault
            (count-bad tally (format nil "~A ~A: ~A" target (name-example example) fault))
            (count-good tally))))))

(defun main (&key words)
  (with-work-folder (work)
    (let ((compiler (find-compiler))
          (tally (make-tally)))
      (dolist (target (or words *targets*))
        (judge-target compiler target work tally))

      (report-tally tally "files have the right rights"))))

(run-driver #'main :about "Tests the rights of written files." :words "[target ...]")
