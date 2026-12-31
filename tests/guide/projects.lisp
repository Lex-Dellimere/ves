;;;; The project of a listing or a case, and what the compiler says on it.

(in-package :run-guide)

(defparameter *core* "CortexM4")

(defparameter *flash*
  (format nil "flash: Region = Region { start = 0x0800_0000, size = 60KiB }~%~%"))

(defparameter *ends* "reactor Main {
    on start {
        Linux::exit(0)
    }
}
")

(defstruct answer
  code
  said)

(defun read-standard-build ()
  (read-text (project-path "tests/lisp/board_build.ves")))

(defun make-linux-build (level)
  (replace-text (read-text (project-path "tests/programs/shared/build.ves"))
                "proof = Flow"
                (format nil "proof = ~A" level)))

(defun make-build-file (project level)
  (if (starts-with "Linux" project)
      (replace-text (make-linux-build (or level "Errors")) "LinuxX86_64" project)
      (let ((text (read-standard-build)))
        (when (string= project *core*)
          (setf text (replace-text text "board = FeatherF405" (format nil "target = ~A" *core*))))

        (replace-text text
                      "proof = Contracts"
                      (format nil "proof = ~A" (or level "Contracts"))))))

(defun copy-toolchain (folder)
  "A compiler with a library of its own, into which a listing of a board is written."
  (let ((copy (join-path folder "toolchain"))
        (beside (folder-of (folder-of *compiler*))))
    (dolist (name '("core" "stdlib" "targets" "chips" "boards"))
      (copy-folder (join-path beside name) (join-path copy name)))

    (copy-file *compiler* (join-path copy "build/ves"))

    copy))

(defun read-beside (name)
  (read-text (join-path *sources* name)))

(defun write-modules (project text)
  (multiple-value-bind (modules others) (split-modules text)
    (loop for (name . lines) in modules
          do (write-text (join-path project "src" (name-module-file name))
                         (format nil "~{~A~%~}" lines)))

    (write-text (join-path project "src/main.ves")
                (if (string= others "")
                    (read-beside "empty.ves")
                    (format nil "~A~%" others)))))

(defun write-listing (project text how level)
  "Writes a listing that is a program, a part of one or a module of the library."
  (let* ((target (or (find-setting how "project") "board"))
         (keeps-flash (and (starts-with "Linux" target) (contains " in flash " text))))
    (write-text (join-path project "build.ves")
                (concatenate 'string
                             (if keeps-flash *flash* "")
                             (make-build-file target level)))))

(defun write-board-module (path listing)
  "Writes the listing, which is a part of the file, with the use lines of the file."
  (let ((uses (mapcar #'first (find-matches "(?m)^    use [\\w:]+$" (read-text path))))
        (lines (split-lines listing)))
    (write-text path (format nil "~{~A~%~}"
                             (append (list (first lines)) uses (rest lines))))))

(defun make-board-main (board listing main)
  "The main of the row with the first device of the listing owned in its reactor."
  ;; The compiler reads the file of a board only when the program names something in it.
  (destructuring-bind (whole name kind)
      (or (find-match "(?m)^    ([a-z]\\w*): ([A-Z]\\w*) = " listing)
          (error "the listing of ~A declares no device" board))
    (declare (ignore whole))

    (format nil "use Boards::~A~%~%~A"
            board
            (replace-once main
                          (format nil "reactor Main {~%")
                          (format nil "reactor Main {~%    owns ~A: ~A = Boards::~A::~A~%"
                                  name kind board name)))))

(defun lay-out (folder text how level)
  "Writes the project, and returns it with the compiler that builds it."
  (let ((project (join-path folder "project"))
        (compiler *compiler*))
    (when (is-folder project)
      (delete-folder project))

    (make-folder (join-path project "build"))

    (cond ((equal (find-setting how "file") "build")
           (write-text (join-path project "build.ves") (format nil "~A~%" text))
           (write-text (join-path project "src/main.ves")
                       (read-beside (find-setting how "main"))))
          ((find-setting how "board")
           (let ((board (find-setting how "board"))
                 (toolchain (copy-toolchain folder)))
             (write-listing project text how level)
             (write-board-module (join-path toolchain "boards" board (name-module-file board))
                                 text)
             (write-text (join-path project "src/main.ves")
                         (make-board-main board text (read-beside (find-setting how "main"))))
             (setf compiler (join-path toolchain "build/ves"))))
          (t
           (write-listing project text how level)
           (write-modules project text)))

    (values project compiler)))

(defun compile-project (compiler project)
  (let ((outcome (run-program (list compiler project) :seconds 20)))
    (if (outcome-timed-out outcome)
        (make-answer :code 1 :said "the compiler took over 20 s")
        (make-answer :code (find-shell-code outcome)
                     :said (concatenate 'string
                                        (outcome-output outcome)
                                        (outcome-errors outcome))))))

(defun list-missing-names (said)
  (mapcar #'second
          (find-matches "error\\[V0201\\]: (?:\\w+::)?(\\w+) is declared nowhere" said)))

(defun build-listing (folder text nearby how level)
  "Builds the listing, and adds what it names from the listings nearby until it lacks no name."
  (let ((added (loop for name in (split-text (or (find-setting how "with") "") ",")
                     unless (string= name "")
                       collect (or (gethash name nearby)
                                   (error "no listing nearby names ~A" name))))
        (tried nil))
    (loop repeat 25
          do (multiple-value-bind (project compiler)
                 (lay-out folder
                          (format nil "~{~A~^~%~%~}" (cons text added))
                          how
                          level)
               (let* ((answer (compile-project compiler project))
                      (fresh (remove-if-not (lambda (name)
                                              (and (gethash name nearby)
                                                   (not (member name tried :test #'string=))))
                                            (list-missing-names (answer-said answer)))))
                 (unless fresh
                   (return-from build-listing answer))

                 (dolist (name (remove-duplicates fresh :test #'string= :from-end t))
                   (push name tried)

                   (unless (member (gethash name nearby) added :test #'string=)
                     (setf added (append added (list (gethash name nearby)))))))))

    (make-answer :code 1 :said "too many missing names")))
