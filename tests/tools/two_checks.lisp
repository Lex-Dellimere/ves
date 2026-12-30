;;;; A build first leaves out the files of the library that nobody names, and looks at all of them
;;;; when something is wrong. Tests that it says and makes the same as a build with all of them.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "../running/checks" "small_projects")

(defpackage :two-checks
  (:use :cl :ves-base :ves-base/json :checks :small-projects))

(in-package :two-checks)

(defparameter *good* "Log::info(\"it runs\")")
(defparameter *wrong* "first: u8 = true")
(defparameter *far* "n = seal_whole(1)"
  "It names a function that only a file of the library explains.")

(defconstant +sigpipe+ 13)

;;; Projects

(defun write-main (line)
  (replace-once *good-main* "        Linux::exit(0)"
                (format nil "        ~A~%        Linux::exit(0)" line)))

(defun make-project (folder name line &optional (more ""))
  "A project with the line in its program and more text behind it. Gives its folder."
  (write-project (join-path folder name)
                 (read-settings)
                 (join-texts (list (write-main line) more))))

(defun has-built-program (project)
  (is-file (find-built-program project)))

(defun ask-odd (start words)
  "The exit code and all that is printed, when the compiler starts behind the words of start."
  (let ((outcome (run-program (append start (list (find-compiler)) words) :seconds 120)))
    (list (outcome-code outcome) (join-outputs outcome))))

(defun ask (&rest words)
  (ask-odd '() words))

(defun check-answer (words wanted-code &rest parts)
  "Gives what is printed, which has to hold the parts."
  (destructuring-bind (code printed) (apply #'ask words)
    (check-same (format nil "the exit code of~{ ~A~}" words) code wanted-code)
    (apply #'check-parts printed parts)

    printed))

;;; Odd starts

(defun check-same-answers (folder start)
  "A good project and two with an error get the usual answer behind the words of start."
  (loop for line in (list *good* *wrong* *far*)
        for name in '("good" "wrong" "far")
        for project = (make-project folder name line)
        do (dolist (word '("build" "check" "report"))
             (let* ((usual (ask word project))
                    (has-program (has-built-program project)))
               (check-same (format nil "~A of ~A" word name)
                           (ask-odd start (list word project))
                           usual)
               (check-same (format nil "the code of ~A of ~A" word name)
                           (zerop (first usual))
                           (string= name "good"))
               (check-same "whether there is a program" (has-built-program project)
                           has-program)))))

(defun ignored-children (folder)
  (check-same-answers folder (list-odd-start "no-children")))

(defun process-namespace (folder)
  (let ((start '("unshare" "-Urp")))
    (if (has-succeeded (run-program (append start '("true"))))
        (check-same-answers folder start)
        (print-line "process-namespace is left out, since there are no namespaces here"))))

(defun closed-handles (folder)
  (dolist (handles '((0) (1) (2) (0 1) (1 2) (0 2) (0 1 2)))
    (let ((start (apply #'list-odd-start
                        (loop for handle in handles
                              collect (format nil "no-handle-~D" handle)))))
      (loop for (kind line . wanted) in `(("good" ,*good* 0 t) ("far" ,*far* 1 nil))
            for name = (format nil "~A~{_~D~}" kind handles)
            for project = (make-project folder name line)
            for code = (first (ask-odd start (list "build" project)))
            do (check-same name (list code (has-built-program project)) wanted)))))

(defun new-project-once (folder)
  "Without a reader the command ends by a signal, and it has made the project before."
  (let ((outcome (run-program (append (list-odd-start "no-reader")
                                      (list (find-compiler) "new" "made" "Pico2"))
                              :folder folder :seconds 20)))
    (check-same "the signal" (outcome-signal outcome) +sigpipe+)
    (check-same "the errors" (outcome-errors outcome) "")
    (check-that "there is a project" (is-file (join-path folder "made/build.ves")))))

;;; The library

(defun far-names (folder)
  "The help for an unknown name comes from a file of the library that nothing named."
  (let ((list "list: [u8; 2] = [1, 2]"))
    (check-answer (list "check"
                        (make-project folder "field"
                                      (format nil "~A~%        n = list.wipe()" list)))
                  1 "V0114")
    (check-answer (list "check" (make-project folder "module" "n = CCM::seal(1)"))
                  1 "use Crypto::CCM")))

(defun copy-compiler (folder)
  "A second home of the compiler, whose library may be changed. Gives its folder."
  (let* ((home (folder-of (folder-of (real-path (find-compiler)))))
         (copy (join-path folder "home")))
    (dolist (part '("core" "stdlib" "targets" "chips" "boards"))
      (copy-folder (join-path home part) (join-path copy part)))

    (make-folder (join-path copy "build"))
    (copy-file (find-compiler) (join-path copy "build/ves"))

    copy))

(defun break-library-file (path)
  "Puts a function that can't be read at the start of the module."
  (let* ((text (read-text path))
         (head (format nil "{~%"))
         (place (+ (length head)
                   (search head text :start2 (search "module " text)))))
    (write-text path (format nil "~A    broken(a: u32 = none {~%~A"
                             (subseq text 0 place)
                             (subseq text place)))))

(defun make-naming-project (folder)
  "A good project that uses the module with the mistake."
  (let ((project (make-project folder "naming" *good*)))
    (write-files project "src/main.ves"
                 (format nil "use Crypto::CBOR~%~%~A" (write-main *good*)))))

(defun broken-library (folder)
  "A mistake in a file of the library is told by check with library, and to whoever names the
module."
  (let* ((home (copy-compiler folder))
         (compiler (join-path home "build/ves"))
         (plain (make-project folder "plain" *good*))
         (naming (make-naming-project folder)))
    (break-library-file (join-path home "stdlib/crypto/cbor.ves"))

    (check-that "a project that names no such module builds"
                (has-succeeded (run-program (list compiler "build" plain) :seconds 120)))

    (loop for words in `(("check" ,plain "library") ("build" ,naming) ("check" ,naming))
          for outcome = (run-program (cons compiler words) :seconds 120)
          do (check-same "the exit code" (outcome-code outcome) 1)
             (check-parts (join-outputs outcome) "V0110" "cbor.ves"))))

;;; Limits and order

(defun write-many-functions (count)
  (with-output-to-string (text)
    (loop for index below count
          do (format text "~%f~D() = u32 -> ~:*~D~%" index))))

(defun limit-of-functions (folder)
  "The limit counts the functions of the project, so an error in it doesn't change the count."
  (let ((many (write-many-functions 64000))
        (too-many (write-many-functions 65100)))
    (check-answer (list "check" (make-project folder "good" *good* many)) 0)
    (check-that "an error is no limit"
                (not (contains "V0117"
                               (check-answer (list "check"
                                                   (make-project folder "wrong" *wrong* many))
                                             1 "V0510"))))
    (check-answer (list "check" (make-project folder "full_good" *good* too-many)) 1 "V0117")
    (check-answer (list "check" (make-project folder "full_wrong" *wrong* too-many)) 1 "V0117")))

(defun copy-long-program (project)
  "A program of many files, on which a report has much to say."
  (copy-folder (project-path "tests/crypto/programs/lattices/src") (join-path project "src"))

  (dolist (name '("questions.ves" "vectors.ves"))
    (copy-file (project-path "tests/crypto/shared" name) (join-path project "src" name))))

(defun is-before (one two)
  "Says whether a place stands before another or is the same."
  (destructuring-bind ((first-file first-line) (second-file second-line)) (list one two)
    (or (string< first-file second-file)
        (and (string= first-file second-file)
             (<= first-line second-line)))))

(defun list-places-by-kind (findings)
  "Pairs of a kind and its places in the order of the report."
  (let ((places (make-hash-table :test 'equal)))
    (loop for finding across findings
          do (push (list (read-field finding "file") (read-field finding "line"))
                   (gethash (read-field finding "kind") places)))

    (loop for kind being the hash-keys of places using (hash-value list)
          collect (cons kind (reverse list)))))

(defun order-of-findings (folder)
  "The findings of a report stand in the order of their files and lines."
  (let ((project (make-project folder "long" *good*)))
    (copy-long-program project)

    (let* ((outcome (run-ves (list "report" project "--json") :seconds 120))
           (findings (read-field (parse-json (outcome-output outcome)) "findings")))
      (check-same "the exit code" (outcome-code outcome) 0)
      (check-that "there are many findings" (> (length findings) 10))

      (loop for (kind . places) in (list-places-by-kind findings)
            do (loop for (one two) on places
                     while two
                     do (check-that (format nil "~A: ~S stands before ~S" kind one two)
                                    (is-before one two)))))))

;;; All tests

(defparameter *tests*
  '(ignored-children process-namespace closed-handles new-project-once far-names broken-library
    limit-of-functions order-of-findings))

(defun is-wanted (test words)
  (or (null words)
      (some (lambda (word) (contains word (string-downcase test))) words)))

(defun main (&key words)
  (report-tally (check-all (lambda (test)
                             (with-work-folder (folder)
                               (funcall test folder)
                               nil))
                           (remove-if-not (lambda (test) (is-wanted test words)) *tests*)
                           :name #'string-downcase)
                "tests of the two checks are good"))

(run-driver #'main
            :about "Tests the build that leaves out most of the library. VES names the compiler."
            :words "parts of the names of tests, or none for all")
