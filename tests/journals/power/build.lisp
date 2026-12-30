;;;; Builds a program of a test with the flash of a shape.

(in-package :journal-power)

(defconstant +flash-start+ #x08000000)

(defparameter *jumps*
  '(("LinuxX86_64" . "Native::x86(\"48 89 C4 FF E2\", stack, load(entry))")
    ("LinuxThumb"
     . "Native::thumb(\"0100 0110 1aaa a101 0100 0111 0bbb b000\", stack, load(entry))")))

(defparameter *chip-instructions*
  '(("1111 0011 1011 1111 1000 1111 0100 1111" . "nothing()")
    ("1111 0011 1110 1111 1000 dddd 0001 0000" . "mask()")
    ("1011 0110 0111 0010" . "set_mask(1)")
    ("1011 0110 0110 0010" . "set_mask(0)")))

(define-condition build-failed (error)
  ((reason :initarg :reason :reader failure-reason))
  (:report (lambda (fault stream)
             (write-string (failure-reason fault) stream))))

(defstruct driver-of-chip
  "A chip's own driver, which stands between journal and flash, and where its region starts."
  file
  offset)

(defun spell-chip-driver (path)
  "The driver of a chip, with its registers and its flash in the hands of the module Chip."
  (let ((text (read-text path)))
    (loop for (bits . name) in *chip-instructions*
          do (setf text (replace-text text
                                      (format nil "Native::thumb(\"~A\")" bits)
                                      (format nil "Chip::~A" name))))

    (dolist (name '("load_word" "store_word"))
      (setf text (replace-text text
                               (format nil "Native::~A(" name)
                               (format nil "Chip::~A(" name))))

    text))

(defun make-tree (ves-folder work)
  "A folder of Ves in the work folder, whose targets the test may change."
  (let ((tree (join-path work "tree")))
    (make-folder (join-path tree "build"))

    (dolist (part '("core" "stdlib" "chips" "boards"))
      (let ((link (join-path tree part)))
        (unless (or (is-file link) (is-folder link))
          (sb-posix:symlink (join-path ves-folder part) link))))

    (unless (is-folder (join-path tree "targets"))
      (copy-folder (join-path ves-folder "targets") (join-path tree "targets")))

    (copy-file (join-path ves-folder "build/ves") (join-path tree "build/ves"))

    tree))

(defun list-flash-changes (shape)
  (list (list "count = 2, size = 512,"
              (format nil "count = ~D, size = ~D," (shape-count shape) (shape-sector shape)))
        (list "unit: usize = 4 $" (format nil "unit: usize = ~D $" (shape-unit shape)))
        (list "repeats: bool = true $"
              (format nil "repeats: bool = ~:[false~;true~] $" (shape-repeats shape)))
        (list (rest (assoc "LinuxX86_64" *jumps* :test #'string=))
              (rest (assoc *target* *jumps* :test #'string=)))))

(defun spell-flash (shape)
  (let ((text (read-text (join-path *home* "flash.ves"))))
    (loop for (old new) in (list-flash-changes shape)
          do (setf text (replace-once text old new)))

    text))

(defun spell-chip-module (text driver)
  "The module Chip: the flash of the model, with the registers of a chip."
  (let ((module (replace-text (replace-text text "module Flash {" "module Chip {")
                              "0x0800_0000 $"
                              (format nil "~D $" (+ +flash-start+ (driver-of-chip-offset driver)))))
        (registers (read-text (join-path *home* "registers.txt"))))
    (format nil "~A~%~A"
            (cut-ending "}" (string-right-trim '(#\Space #\Newline #\Tab) module))
            registers)))

(defun place-flash (ves-folder tree shape source driver)
  "Writes the flash of the model into the targets and gives the source of the program."
  (let ((chip (join-path tree "targets/Linux/chip.ves"))
        (flash (join-path tree "targets/Linux/flash.ves"))
        (text (spell-flash shape)))
    (when (is-file chip)
      (delete-path chip))

    (cond (driver
           (write-text chip (spell-chip-module text driver))
           (write-text flash
                       (spell-chip-driver (join-path ves-folder (driver-of-chip-file driver))))

           (replace-text source "Flash::" "Chip::"))
          (t
           (write-text flash text)

           source))))

(defun spell-settings (regions)
  (format nil "~:{~A: Region = Region { start = ~D, size = ~D }~%~}~%~
               build: Project = Project { entry = \"src/main.ves\", target = ~A, proof = Flow }~%"
          (loop for (word at size) in regions
                collect (list word (+ +flash-start+ at) size))
          *target*))

(defun build-program (ves-folder work name shape source &key regions driver)
  "The path of the program. ves-folder holds build/ves, library and targets."
  (let* ((tree (make-tree ves-folder work))
         (main (place-flash ves-folder tree shape source driver))
         (folder (join-path work name))
         (program (join-path folder "build/program")))
    (make-folder (join-path folder "src"))
    (write-text (join-path folder "build.ves")
                (spell-settings (or regions (list (list "flash" 0 (shape-size shape))))))
    (write-text (join-path folder "src/main.ves") main)
    (copy-file (join-path *home* "power.ves") (join-path folder "src/power.ves"))

    (let ((made (run-program (list (join-path tree "build/ves") folder) :seconds 100)))
      (unless (and (has-succeeded made) (is-file program))
        (error 'build-failed
               :reason (format nil "~A for ~A does not build:~%~A~A"
                               name (describe-shape shape)
                               (outcome-output made) (outcome-errors made)))))

    program))
