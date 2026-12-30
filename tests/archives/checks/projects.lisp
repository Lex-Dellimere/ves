;;;; Makes a project with an archive, builds it and counts what comes out.

(in-package :ves-archives)

(defvar *work* nil
  "The folder that holds the projects.")

(defvar *filter* "")

(defvar *tally* nil)

(defun count-result (name is-good &optional (detail ""))
  (if is-good
      (count-good *tally*)
      (count-bad *tally* (format nil "~A ~A" name (cut-text detail 400)))))

(defun is-wanted (name)
  (contains *filter* name))

(defun run-command (words &optional folder)
  (run-program words :folder folder :seconds 120))

(defun read-code (outcome)
  "The exit code, or the signal below 0."
  (or (outcome-code outcome)
      (- (outcome-signal outcome))))

(defun describe-text (text)
  "The text between quotes with its ends of lines written out, or None."
  (if text
      (format nil "'~A'" (replace-text text (string #\Newline) "\\n"))
      "None"))

(defun join-outputs (outcome)
  (format nil "~A~A" (outcome-output outcome) (outcome-errors outcome)))

(defun replace-first (text old new)
  (let ((place (search old text)))
    (if place
        (format nil "~A~A~A" (subseq text 0 place) new (subseq text (+ place (length old))))
        text)))

(defun replace-in-file (path old new)
  (write-text path (replace-text (read-text path) old new)))

(defun path-in (folder &rest parts)
  (apply #'join-path folder parts))

(defun prepare-folder (name &optional (project "linking"))
  (let ((folder (join-path *work* name)))
    (copy-folder (join-path *home* project) folder)
    (copy-file (project-path "tests/programs/shared/show.ves") (path-in folder "src/show.ves"))
    (replace-in-file (path-in folder "build.ves") "LinuxX86_64" *target*)

    folder))

(defun choose-compiler (name)
  "The words of the C compiler for a source, which is the C++ one for a .cpp file."
  (if (ends-with ".cpp" name)
      (cons (replace-text (first *compiler*) "gcc" "g++") (rest *compiler*))
      *compiler*))

(defun compile-sources (folder sources flags)
  "Compiles each source and returns the object files. A source is a list of the name and the text,
and a text of NIL stands for a file that the folder holds."
  (loop for (name body) in sources
        do (when body
             (write-text (path-in folder name) body))
        collect (let ((made (run-command (append (choose-compiler name)
                                                 (list "-c")
                                                 *core*
                                                 flags
                                                 (list "-w" name))
                                         folder)))
                  (unless (has-succeeded made)
                    (error "~A" (outcome-errors made)))

                  (format nil "~A.o" (subseq name 0 (position #\. name :from-end t))))))

(defun write-archive (folder objects &key (how "rcs") (name "libvendor.a"))
  (let ((path (path-in folder name)))
    (when (is-file path)
      (delete-path path))

    (run-command (append (list (name-tool "ar") how name) objects) folder)))

(defun build-project (folder)
  (run-command (list "timeout" "20" (find-compiler) folder "all")))

(defun run-built (folder)
  (run-command (list-runner-words "./build/program") folder))

(defun link-comparison (folder libraries)
  (run-command (append (list (name-tool "gcc"))
                       *core*
                       (list "-O2" "-w" "compare.c")
                       libraries
                       *whole*
                       (list "-Wl,--gc-sections" "-Wl,--unresolved-symbols=ignore-all"
                             "-o" "compare"))
               folder))

(defun compare-outputs (name folder)
  (let* ((from-c (run-command (list-runner-words "./compare") folder))
         (from-ves (run-built folder))
         (is-good (and (has-succeeded from-ves)
                       (string= (outcome-output from-c) (outcome-output from-ves))
                       (string/= (outcome-output from-c) ""))))
    (count-result name is-good
                  (format nil "C ~A, Ves ~A exit ~D"
                          (describe-text (outcome-output from-c))
                          (describe-text (outcome-output from-ves))
                          (read-code from-ves)))))

(defun build-and-compare (name folder &optional (libraries '("libvendor.a")))
  (let ((made (build-project folder)))
    (if (or (not (has-succeeded made))
            (not (is-file (path-in folder "build/program"))))
        (count-result name nil (format nil "does not build (~D): ~A"
                                       (read-code made) (join-outputs made)))
        (let ((linked (link-comparison folder libraries)))
          (if (has-succeeded linked)
              (compare-outputs name folder)
              (count-result name nil (format nil "gcc links no C program: ~A"
                                             (outcome-errors linked))))))))

(defun expect-refusal (name folder message &optional (code "V0807"))
  "Counts a build that stops with the code and the message and leaves no program."
  (let* ((made (build-project folder))
         (text (join-outputs made))
         (is-good (and (eql (outcome-code made) 1)
                       (contains code text)
                       (contains message text)
                       (not (is-file (path-in folder "build/program"))))))
    (count-result name is-good (format nil "exit ~D ~A" (read-code made) text))))

(defun expect-output (name folder wanted)
  "Builds the project and counts a run that prints the wanted text."
  (let* ((made (build-project folder))
         (ran (run-built folder)))
    (count-result name (string= (outcome-output ran) wanted)
                  (format nil "~A~A" (outcome-errors made) (outcome-output ran)))))

(defun write-main (folder text)
  (write-text (path-in folder "src/main.ves") text))

(defun read-main (folder)
  (read-text (path-in folder "src/main.ves")))

(defun replace-listed (folder names)
  "Lets the project name these functions of C in place of the two it has."
  (replace-in-file (path-in folder "build.ves") "vendor_first, vendor_second" names))

(defun drop-second (folder)
  (replace-in-file (path-in folder "build.ves") ", vendor_second" ""))

(defun write-both (before first-body &optional (second-body "return value;"))
  "A C source that defines vendor_first and vendor_second."
  (format nil "#include <stdint.h>
~A
uint32_t vendor_first(uint32_t value) { ~A }
uint32_t vendor_second(uint32_t value) { ~A }
"
          before first-body second-body))
