;;;; Builds the programs of tests/programs for Linux on ARM and runs them on the plain machine.

(defpackage :program-suite
  (:use :cl :options :plain-run :shared-work)
  (:export #:run-program-suite))

(in-package :program-suite)

(defparameter *usage*
  "run_programs.lisp COMPILER [WORD]

Runs the programs of tests/programs with this word in their names on the simulated core.
JOBS=<programs at a time>, 4 when it is not given. A long program runs only for its first part.")

(defconstant +most-steps+ 600000)
(defparameter *unfit* '("the system call" "a read of" "a write to")
  "What stops a program that asks for more than the plain machine has.")

(defstruct suite
  (compiler "" :type string)
  (programs nil :type pathname)
  (work nil :type pathname))

(defstruct verdict
  "Outcome is :good, :left or :wrong, and reason what the core said."
  (name "" :type string)
  (outcome :wrong :type keyword)
  (reason "" :type string))

;;; Texts

(defun replace-all (text old new)
  (with-output-to-string (stream)
    (loop with start = 0
          for place = (search old text :start2 start)
          do (write-string text stream :start start :end place)
          while place
          do (write-string new stream)
             (setf start (+ place (length old))))))

(defun trim (text)
  (string-trim '(#\Space #\Tab #\Newline #\Return) text))

(defun begins-with (text start)
  (and (<= (length start) (length text))
       (string= start text :end2 (length start))))

;;; The programs

(defun name-folder (folder)
  (first (last (pathname-directory folder))))

(defun has-file (folder name)
  (probe-file (merge-pathnames name folder)))

(defun is-for-thumb (folder)
  (let ((only (has-file folder "only.txt")))
    (or (null only)
        (search "LinuxThumb" (uiop:read-file-string only)))))

(defun is-wanted (folder word)
  (and (search word (name-folder folder))
       (has-file folder "expected.txt")
       (is-for-thumb folder)
       (not (has-file folder "arguments.txt"))
       (not (has-file folder "timed.txt"))))

(defun list-programs (suite word)
  (sort (remove-if-not (lambda (folder) (is-wanted folder word))
                       (uiop:subdirectories (suite-programs suite)))
        #'string< :key #'name-folder))

(defun copy-shared-file (suite name place)
  (uiop:copy-file (merge-pathnames (concatenate 'string "shared/" (file-namestring name))
                                   (suite-programs suite))
                  (merge-pathnames name place)))

(defun aim-at-thumb (settings)
  (let ((text (replace-all (uiop:read-file-string settings) "LinuxX86_64" "LinuxThumb")))
    (with-open-file (stream settings :direction :output :if-exists :supersede)
      (write-string text stream))))

(defun copy-project (suite folder)
  "Copies a program to the work folder and aims it at the simulated core. Gives its folder there."
  (let ((place (merge-pathnames (concatenate 'string (name-folder folder) "/") (suite-work suite))))
    (uiop:run-program (list "cp" "-r"
                            (uiop:native-namestring folder)
                            (uiop:native-namestring place)))
    (uiop:delete-directory-tree (merge-pathnames "build/" place)
                                :validate t
                                :if-does-not-exist :ignore)

    (unless (has-file place "build.ves")
      (copy-shared-file suite "build.ves" place))

    (unless (has-file place "src/show.ves")
      (copy-shared-file suite "src/show.ves" place))

    (aim-at-thumb (merge-pathnames "build.ves" place))
    place))

(defun build-program (suite folder)
  "The path of the program, or NIL when it does not build."
  (let ((place (copy-project suite folder)))
    (uiop:run-program (list "timeout" "200" (suite-compiler suite) (uiop:native-namestring place))
                      :ignore-error-status t)
    (has-file place "build/program")))

;;; Verdicts

(defun drop-last-line (text)
  (subseq text 0 (or (position #\Newline (string-right-trim '(#\Newline) text) :from-end t) 0)))

(defun judge-ending (ending expected)
  "Gives the outcome. What a long program printed so far has to be the start of what is expected."
  (let* ((reason (ending-reason ending))
         (shown (format nil "~A~A" (ending-printed ending) reason))
         (is-part (begins-with expected (drop-last-line shown))))
    (cond ((string= (trim shown) (trim expected)) :good)
          ((not is-part) :wrong)
          ((search "it runs on" reason) :good)
          ((some (lambda (words) (search words reason)) *unfit*) :left)
          (t :wrong))))

(defun judge-program (suite folder)
  (let ((name (name-folder folder))
        (program (build-program suite folder)))
    (if program
        (let ((ending (run-linux-program (uiop:native-namestring program) t +most-steps+)))
          (make-verdict :name name
                        :reason (ending-reason ending)
                        :outcome (judge-ending ending
                                               (uiop:read-file-string
                                                (has-file folder "expected.txt")))))
        (make-verdict :name name :reason "does not build"))))

(defun print-verdicts (verdicts stream)
  (dolist (verdict verdicts)
    (unless (eq (verdict-outcome verdict) :good)
      (format stream "~5@<~(~A~)~> ~A: ~A~%"
              (verdict-outcome verdict) (verdict-name verdict) (verdict-reason verdict))))

  (flet ((count-outcome (outcome)
           (count outcome verdicts :key #'verdict-outcome)))
    (format stream "~D of ~D programs run on the simulated core~%"
            (count-outcome :good)
            (- (length verdicts) (count-outcome :left)))))

;;; The suite

(defun make-work-folder ()
  (let ((path (sb-posix:mkdtemp (uiop:native-namestring
                                 (merge-pathnames "ves-simulated-programs-XXXXXX"
                                                  (uiop:temporary-directory))))))
    (uiop:ensure-directory-pathname path)))

(defun find-programs-folder ()
  (uiop:ensure-directory-pathname
   (truename (merge-pathnames "../../programs/" (find-simulator-folder)))))

(defun find-simulator-folder ()
  (uiop:pathname-directory-pathname (asdf:system-source-file "simulator")))

(defun count-jobs ()
  (read-integer (or (uiop:getenvp "JOBS") "4")))

(defun run-program-suite (words stream)
  "Gives exit code 1 when a program fails."
  (destructuring-bind (&optional compiler (word "")) words
    (unless compiler
      (error 'usage-error :text *usage*))

    (let ((suite (make-suite :compiler (uiop:native-namestring (truename compiler))
                             :programs (find-programs-folder)
                             :work (make-work-folder))))
      (unwind-protect
           (let ((verdicts (map-at-once (lambda (folder) (judge-program suite folder))
                                        (list-programs suite word)
                                        (count-jobs))))
             (print-verdicts verdicts stream)
             (if (find :wrong verdicts :key #'verdict-outcome) 1 0))
        (uiop:delete-directory-tree (suite-work suite) :validate t)))))
