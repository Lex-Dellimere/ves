;;;; Projects made from the programs in sources/, which hold words in capitals to be replaced.

(defpackage :made-projects
  (:use :cl :ves-base :parts)
  (:export #:read-source #:read-pico-build #:make-project))

(in-package :made-projects)

(defparameter *sources* (join-path (this-folder) "sources"))

(defparameter *memories*
  '(("QemuVirt" "0x8000_0000" "0x8010_0000")
    ("QemuVirt64" "0x8000_0000" "0x8010_0000")
    ("FeatherF405" "0x0800_0000" "0x2000_0000")
    ("QemuPC" "0x0200_0000" "0x0240_0000")
    ("Pico" "0x1000_0000" "0x2000_0000")
    ("Pico2" "0x1000_0000" "0x2000_0000"))
  "Where the program and the data of each board begin.")

(defun replace-words (text words)
  "The words are pairs of an old text, which has to be there, and a new one."
  (loop for (old new) on words by #'cddr
        do (unless (contains old text)
             (error "~S does not stand in the program" old))

           (setf text (replace-text text old new)))

  text)

(defun read-source (name &rest words)
  (replace-words (read-text (join-path *sources* (format nil "~A.ves" name))) words))

(defparameter *small-words* '("Pico2" "Pico" "4MiB" "2MiB" "520KiB" "256KiB")
  "What is different in the build.ves of a project for the first Pico.")

(defun read-pico-build (board &rest words)
  "The build.ves of a project for a Pico or a Pico2 with all of its memory, with words replaced."
  (apply #'read-source
         "build_pico"
         (append (when (string= board "Pico") *small-words*)
                 words)))

(defun find-room (board)
  "The size of the data. A PC keeps its map of memory there."
  (if (string= board "QemuPC") "16MiB" "112KiB"))

(defun read-build (board hole)
  "The text of build.ves. A hole is one more region, which holds nothing."
  (if board
      (destructuring-bind (flash sram) (rest (assoc board *memories* :test #'string=))
        (let ((text (read-source "build_board" "FLASH" flash "SRAM" sram "BOARD" board
                                 "112KiB" (find-room board))))
          (if hole
              (format nil "~A~%~A" hole (replace-words text '("sram]" "sram, hole]")))
              text)))
      (read-source "build_linux")))

(defun make-project (name text &key board hole (build (read-build board hole)))
  "Writes the project, also over one that is there, and gives its folder."
  (let ((folder (join-path *work-folder* name)))
    (write-text (join-path folder "build.ves") build)
    (write-text (join-path folder "src/main.ves") text)

    folder))
