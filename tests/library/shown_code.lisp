;;;; Builds the lines of code that stand in the texts of modules, each in a small program.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")

(defpackage :shown-code
  (:use :cl :ves-base :ves-base/patterns))

(in-package :shown-code)

(defparameter *root* (project-path ""))
(defparameter *folders* '("core" "stdlib" "targets" "chips"))

(defstruct piece path module code)

(defun find-text (source)
  (first (rest (find-match "(?s)\\A@module \"\"\"\\n(.*?)\\n\"\"\"\\nmodule " source))))

(defun read-piece (path)
  "The code of a text begins with its first line that stands four letters in."
  (let* ((source (read-text path))
         (text (find-text source))
         (code (and text (find-match "(?ms)^    .*\\z" text))))
    (when code
      (make-piece :path path
                  :module (second (find-match "(?m)^module ([\\w:]+)" source))
                  :code (first code)))))

(defun list-pieces ()
  (loop for folder in *folders*
        append (loop for name in (list-files (join-path *root* folder) :pattern "*.ves" :is-deep t)
                     for piece = (read-piece (join-path *root* folder name))
                     when piece
                       collect piece)))

(defun find-board (piece)
  "The board whose template builds the piece: that of its chip or of its pins."
  (let ((path (piece-path piece))
        (code (piece-code piece)))
    (cond ((or (search "chips/RP2" path) (find-match "\\bgp[0-9]" code)) "Pico")
          ((or (search "chips/STM32F405" path) (search ": Clock = " code)) "FeatherF405")
          (t "Linux"))))

(defun make-reactor (code)
  "Members of a reactor stand in one, and what comes before them stands above it."
  (destructuring-bind (whole above members)
      (find-match "(?s)\\A(.*?)((?:^|(?<=\\n))    owns .*)\\z" code)
    (declare (ignore whole))
    (format nil "~A~%reactor Main {~%~A~%}~%" (replace-matches "(?m)^    " above "") members)))

(defun make-source (module code)
  "Lines without a member of a reactor run at the start of one."
  (join-texts
   (list (if (search "::" module) (format nil "use ~A~%~%" module) "")
         (if (find-match "(?m)^    owns " code)
             (make-reactor code)
             (format nil "reactor Main {~%    on start {~%~A~%    }~%}~%"
                     (replace-matches "(?m)^(?=.)" code "    "))))
   ""))

(defun write-piece (piece folder)
  (let ((board (find-board piece)))
    (write-text (join-path folder "build.ves")
                (read-text (join-path *root* "templates" board "build.ves")))
    (write-text (join-path folder "src/main.ves") (make-source (piece-module piece) (piece-code piece)))))

(defun check-piece (piece work)
  "What the compiler says to the piece when it has to say something, or NIL."
  (let ((folder (join-path work (format nil "~A_~A"
                                        (find-board piece)
                                        (replace-text (piece-module piece) ":" "_")))))
    (write-piece piece folder)

    (let ((outcome (run-program (list (find-compiler) "check" folder) :join-errors t)))
      (unless (and (zerop (outcome-code outcome))
                   (not (find-match "warning\\[" (outcome-output outcome))))
        (outcome-output outcome)))))

(defun main ()
  (let* ((pieces (list-pieces))
         (complaints (with-work-folder (work :parent (join-path *root* "build"))
                       (run-jobs (lambda (piece) (check-piece piece work)) pieces)))
         (good (count nil complaints)))
    (loop for piece in pieces
          for complaint in complaints
          when complaint
            do (print-line "FAIL ~A~%~A" (piece-path piece) complaint))

    (print-line "~D of ~D pieces of code in the texts of modules build" good (length pieces))

    (if (and pieces (= good (length pieces))) 0 1)))

(run-driver #'main
            :about "Builds the lines of code that the texts of modules show.")
