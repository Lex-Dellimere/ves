;;;; What a new name or a new folder of a file changes in the project.

(defpackage :move-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :fixes))

(in-package :move-tests)

(defparameter *sensor* "src/tools/sensor.ves")

(defparameter *bad-name*
  "a module name has letters, digits and underscores, and begins with a letter")

(defun make-spaceless-uri (path)
  (replace-text (make-uri path) " " "%20"))

(defun ask-to-move (workspace old new)
  "The edits for a file or a folder with a new name, or the refusal."
  (request (workspace-editor workspace)
           "workspace/willRenameFiles"
           (make-json-object
            "files"
            (vector (make-json-object "oldUri" (make-uri (locate workspace old))
                                      "newUri" (make-spaceless-uri (locate workspace new)))))))

(defun move-file (workspace old new name)
  "The text of a file after the move."
  (let* ((answer (ask-to-move workspace old new))
         (changes (and answer (read-field answer "changes")))
         (edits (and changes (find-json changes (make-uri (locate workspace name))))))
    (apply-edits (shown-text workspace name) (or edits #()))))

(defmacro with-sensor ((workspace) &body body)
  `(with-workspace (,workspace (copy-project "sensor"))
     (open-file ,workspace)
     (open-file ,workspace :name *sensor*)
     ,@body))

(defparameter *moves*
  `((,*sensor* "src/tools/fine_gauge.ves" "Tools::FineGauge" "FineGauge")
    (,*sensor* "src/sensor.ves" "Sensor" "Sensor")
    (,*sensor* "src/parts/deep/sensor.ves" "Parts::Deep::Sensor" "Sensor")
    ("src/tools" "src/parts" "Parts::Sensor" "Sensor"))
  "An old and a new place, the new name of the module, and what its uses begin with.")

(defun check-move (workspace old new full last)
  (check-same "the file that uses the module"
              (move-file workspace old new *main*)
              (replace-text (replace-text (shown-text workspace)
                                          "Sensor::"
                                          (format nil "~A::" last))
                            "use Tools::Sensor"
                            (format nil "use ~A" full)))
  (check-same "the module"
              (move-file workspace old new *sensor*)
              (replace-once (shown-text workspace *sensor*)
                            "module Tools::Sensor"
                            (format nil "module ~A" full))))

(defun test-move-of-a-module ()
  (with-sensor (workspace)
    (check-each (lambda (move)
                  (apply #'check-move workspace move))
                *moves*
                :name #'second)))

(defun test-move-that-changes-nothing ()
  (with-sensor (workspace)
    (check-each (lambda (move)
                  (destructuring-bind (title old new) move
                    (declare (ignore title))

                    (dolist (name (list *main* *sensor*))
                      (check-same name
                                  (move-file workspace old new name)
                                  (shown-text workspace name)))))
                `(("a file that is no module" ,*main* "src/other.ves")
                  ("a file that leaves the sources" ,*sensor* "../elsewhere/sensor.ves")
                  ("a file that is no program" ,*sensor* "src/tools/sensor.txt")))))

;;; Places that give no module name

(defparameter *bad-places*
  '("src/tools/2nd log.ves" "src/tools/2nd.ves" "src/tools/my.log.ves" "src/tools/___.ves"
    "src/tools/fine-log.ves" "src/tools/.ves" "src/tools/übung.ves" "src/.ves" "src/2/log.ves"))

(defun check-refusal (workspace old new reason)
  (let ((answer (ask-to-move workspace old new)))
    (check-same "the refusal" (and answer (find-json answer "message")) reason)))

(defun test-refused-moves ()
  (with-sensor (workspace)
    (check-each (lambda (place)
                  (check-refusal workspace *sensor* place *bad-name*))
                *bad-places*
                :name #'identity)
    (check-refusal workspace "src/tools" "src/my tools" *bad-name*)
    (check-refusal workspace
                   *sensor*
                   "src/linux.ves"
                   "the program uses a module of the library or the board with this name")))

(defun test-refused-move-in-a-broken-text ()
  (with-sensor (workspace)
    (show-text workspace (format nil "~Awrong" (shown-text workspace)))
    (check-refusal workspace *sensor* "src/tools/2nd log.ves" *bad-name*)))

;;; Capitals

(defparameter *port-file* "src/io/usb_port.ves")

(defparameter *port-module*
  (list-lines "module IO::USBPort {"
              "    size: u32 = 4 $ {"
              "        public"
              "    }"
              "}"))

(defparameter *port-program*
  (join-texts (list (format nil "use IO::USBPort~%~%")
                    (program "Linux::exit(wrap(USBPort::size, u8))"))))

(defun test-capitals-of-a-module-stay ()
  (with-workspace (workspace (copy-project "sensor"))
    (write-file workspace *port-module* *port-file*)
    (write-file workspace *port-program*)
    (open-file workspace)
    (check-same "the program"
                (move-file workspace *port-file* "src/io/fast_usb.ves" *main*)
                (replace-text *port-program* "USBPort" "FastUSB"))
    (check-refusal workspace
                   *port-file*
                   *sensor*
                   "another module has this name already")))
