;;;; The number of the shape of a journal, which changes with a field, its name and its unit.

(in-package :journal-checks)

(defun write-shaped-program (unit-line field)
  (write-lines
   (list unit-line
         "type Settings: journal in flash version 1 {"
         (format nil "    ~A = 0" field)
         "}"
         ""
         "reactor Main {"
         "    owns storage: Region = flash"
         ""
         "    on start {"
         "        held = Settings::recover(storage)"
         (format nil "        value = held.~A" (first (split-text field ":")))
         "        Log::info(\"{value}\")"
         "    }"
         "}")))

(defun read-shapes (path)
  (when (is-file path)
    (loop for line in (split-lines (read-text path))
          for found = (find-match ".*shape = ([0-9]*) " line)
          when found
            collect (second found))))

(defun find-shapes (work unit-line field)
  "The numbers in the code that the build writes for a journal of this one field."
  (let ((project (join-path work "shape")))
    (when (is-folder project)
      (delete-folder project))

    (write-project project (write-shaped-program unit-line field))
    (run-deep (list "timeout" "20" (find-compiler) project))

    (read-shapes (join-path project "build/gen/part_1.ves"))))

(defun check-shapes (work)
  (let* ((shapes (loop for (unit-line field) in '(("" "number: u32")
                                                  ("unit rpm" "number: u32 of rpm")
                                                  ("unit volt" "number: u32 of volt")
                                                  ("" "field_14714: u32"))
                       append (find-shapes work unit-line field)))
         (apart (remove-duplicates shapes :test #'string=)))
    (report-check "shapes"
                  (and (= (length apart) 4)
                       (= (length shapes) 4)
                       (notany (lambda (shape) (member shape '("" "0") :test #'string=)) shapes))
                  (format nil " ~{~A~^ ~}" shapes))))
