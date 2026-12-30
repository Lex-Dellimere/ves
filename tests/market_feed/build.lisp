;;;; Builds and runs the programs that the tests of the market feed compare. Other scripts load it.

(require "asdf")

(defparameter *here* (directory-namestring *load-truename*))
(defparameter *root* (namestring (truename (merge-pathnames "../../" *here*))))
(defparameter *ves* (or (uiop:getenv "VES") (concatenate 'string *root* "build/ves")))

(defparameter *example*
  (or (uiop:getenv "EXAMPLE") (concatenate 'string *root* "examples/market_feed/")))

(defparameter *targets* '("LinuxX86_64" "LinuxThumb" "LinuxRISCV32" "LinuxRISCV64" "LinuxArm64"))

(defparameter *feed-modules* '("feed.ves" "itch.ves" "ring.ves"))

(defparameter *replay-settings* "build: Project = Project {
    entry = \"src/main.ves\",
    target = ~A,
    proof = Errors,
}
")

(defun find-runner (target)
  "The emulator that runs a program for a target on this machine, as a list of words."
  (cond ((string= target "LinuxThumb") '("qemu-arm"))
        ((string= target "LinuxRISCV32")
         (list (namestring (merge-pathnames ".local/opt/qemu-user/bin/qemu-riscv32"
                                            (user-homedir-pathname)))))
        ((string= target "LinuxRISCV64") '("qemu-riscv64"))
        ((string= target "LinuxArm64") '("qemu-aarch64"))
        (t '())))

(defun make-work-folder (prefix)
  (let* ((mark (random (expt 36 8) (make-random-state t)))
         (folder (format nil "~Abuild/~A.~36R/" *root* prefix mark)))
    (ensure-directories-exist folder)
    folder))

(defun remove-work-folder (folder)
  (uiop:delete-directory-tree (pathname folder) :validate t :if-does-not-exist :ignore))

(defun fail (control &rest arguments)
  (format t "FAIL ~?~%" control arguments)
  (uiop:quit 1))

(defun read-bytes (path)
  (with-open-file (file path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length file) :element-type '(unsigned-byte 8))))
      (read-sequence bytes file)
      bytes)))

(defun write-text (path text)
  (with-open-file (file path :direction :output :if-exists :supersede)
    (write-string text file)))

(defun start-program (words &key (output nil) (error-output nil))
  "Starts a program with an unlimited stack, which the Ves compiler and its programs need."
  (uiop:launch-program (list* "prlimit" "--stack=unlimited" words)
                       :output output
                       :error-output error-output))

(defun wait-for-all (processes)
  (mapcar #'uiop:wait-process processes))

(defun run-in-batches (starters size)
  "Calls each starter, which starts a program, with at most size programs running at once."
  (loop for batch on starters by (lambda (rest) (nthcdr size rest))
        do (wait-for-all (loop for starter in batch
                               repeat size
                               collect (funcall starter)))))

(defun make-project-folder (folder)
  (ensure-directories-exist (concatenate 'string folder "src/"))
  (ensure-directories-exist (concatenate 'string folder "build/"))
  folder)

(defun copy-module (name folder &optional (as name))
  (uiop:copy-file (format nil "~Asrc/~A" *example* name) (format nil "~Asrc/~A" folder as)))

(defun prepare-replay (work target)
  "Fills a project that runs the modules of the example on a capture, for one target."
  (let ((folder (make-project-folder (format nil "~A~A/" work target))))
    (dolist (module *feed-modules*)
      (copy-module module folder))

    (uiop:copy-file (concatenate 'string *here* "replay.ves")
                    (concatenate 'string folder "src/main.ves"))
    (write-text (concatenate 'string folder "build.ves") (format nil *replay-settings* target))
    folder))

(defun prepare-card (work)
  (let ((folder (make-project-folder (concatenate 'string work "card/"))))
    (dolist (module (cons "main.ves" *feed-modules*))
      (copy-module module folder))

    (uiop:copy-file (concatenate 'string *example* "build.ves")
                    (concatenate 'string folder "build.ves"))
    folder))

(defun start-build (folder)
  (start-program (list *ves* "build" folder)
                 :output (concatenate 'string folder "log")
                 :error-output :output))

(defun find-program (folder)
  (let ((program (concatenate 'string folder "build/program")))
    (unless (probe-file program)
      (fail "~A does not build~%~A"
            folder
            (uiop:read-file-string (concatenate 'string folder "log"))))
    program))

(defun build-c (work name)
  (let ((program (concatenate 'string work name)))
    (uiop:run-program (list "gcc" "-O2" "-mavx2" "-o" program (format nil "~A~A.c" *here* name)))
    program))

(defun list-capture-words (seed total path flags)
  (list* "sbcl" "--script" (concatenate 'string *here* "capture.lisp")
         (princ-to-string seed) (princ-to-string total) path flags))

(defun start-capture (seed total path &rest flags)
  "Starts the maker of a capture, which writes path and path.expected."
  (uiop:launch-program (list-capture-words seed total path flags)))

(defun make-capture (seed total path &rest flags)
  "Makes a capture and gives the line that counts its packets and messages."
  (uiop:run-program (list-capture-words seed total path flags) :output :string))
