;;;; The case files of the reference, and the build.ves that a case without one gets.

(in-package :ves-tests)

(defparameter *head*
  "^=== (\\w+): (.*?)(?: at (Flow|Errors|Contracts|Timing))?(?: for (\\w+))?$")

(defparameter *linux*
  "build: Project = Project {
    entry = \"src/main.ves\",
    target = ~A,
    image = Image { format = ELF },
    proof = ~A,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")

(defparameter *pico*
  "flash: Region = Region { start = 0x1000_0000, size = 4MiB }
sram: Region = Region { start = 0x2000_0000, size = 520KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = Pico2,
    regions = [flash, sram],
    proof = LEVEL,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
")

(defstruct source
  "A file of a case, with its lines in the reverse order."
  path
  lines)

(defstruct kase
  name
  want
  level
  target
  place
  sources)

(defun trim-end (line)
  (string-right-trim '(#\Space #\Tab #\Return #\Page) line))

(defun start-case (line place)
  "The case that the head line starts."
  (destructuring-bind (whole name want level target)
      (or (find-match *head* (trim-end line))
          (error "~A is no case" place))
    (declare (ignore whole))

    (make-kase :name name
               :want want
               :level (or level "Errors")
               :target (or target "LinuxX86_64")
               :place place
               :sources (list (make-source :path "src/main.ves")))))

(defun find-source (kase path)
  (find path (kase-sources kase) :key #'source-path :test #'string=))

(defun start-source (kase path)
  "Starts the file of this path empty, and returns it."
  (let ((known (find-source kase path)))
    (cond (known
           (setf (source-lines known) nil)
           known)
          (t
           (let ((source (make-source :path path)))
             (setf (kase-sources kase) (append (kase-sources kase) (list source)))

             source)))))

(defun read-cases (path file-name)
  (let ((cases nil)
        (into nil))
    (loop for line in (split-lines (read-text path))
          for number from 1
          for place = (format nil "~A:~D" file-name number)
          do (cond ((starts-with "===" line)
                    (push (start-case line place) cases)
                    (setf into (first (kase-sources (first cases)))))
                   ((and (starts-with "--- " line) cases)
                    (setf into (start-source (first cases)
                                             (string-trim '(#\Space #\Tab) (subseq line 4)))))
                   (into
                    (push line (source-lines into)))))

    (nreverse cases)))

(defun join-source (source)
  "The text of the file, with just one line end at its end."
  (format nil "~A~%"
          (string-right-trim '(#\Newline)
                             (format nil "~{~A~%~}" (reverse (source-lines source))))))

(defun is-linux-target (target)
  (or (string= target "LinuxX86_64")
      (and (find-emulator target) t)))

(defun make-board-build (target level root)
  "The build.ves of the first listing of tests/conformance.md, for this target or board."
  (let* ((document (read-text (join-path root "tests/conformance.md")))
         (listing (second (split-text document "```")))
         (text (format nil "~A~%" (string-trim '(#\Newline) listing))))
    (setf text (if (starts-with "Cortex" target)
                   (replace-matches " *silicon = .*\\n"
                                    (replace-matches "board = \\w+"
                                                     text
                                                     (format nil "target = ~A" target))
                                    "")
                   (replace-matches "board = \\w+" text (format nil "board = ~A" target))))

    (replace-text text "proof = Timing" (format nil "proof = ~A" level))))

(defun make-case-build (target level root)
  "The build.ves of a case that brings none."
  (cond ((is-linux-target target) (format nil *linux* target level))
        ((string= target "Pico2") (replace-text *pico* "LEVEL" level))
        (t (make-board-build target level root))))
