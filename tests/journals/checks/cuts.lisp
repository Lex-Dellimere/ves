;;;; The program that cuts the power of its own journal, in five manners.

(in-package :journal-checks)

(defun name-cuts-program (work)
  (join-path work "cuts/build/program"))

(defun build-cuts (work)
  "Whether the program builds."
  (let ((project (join-path work "cuts")))
    (copy-folder (join-path *home* "src") (join-path project "src"))
    (copy-settings project)

    (let ((made (run-program (list "timeout" "60" (find-compiler) project) :stack :unlimited)))
      (unless (has-succeeded made)
        (write-string (outcome-output made) *error-output*))

      (write-string (outcome-errors made) *error-output*)

      (has-succeeded made))))

(defun check-manner (work manner amount)
  (let* ((made (run-deep (list "timeout" "300" (name-cuts-program work) "1" amount manner)))
         (printed (format nil "~{~A ~}" (last (split-lines (outcome-output made)) 2))))
    (print-line "manner ~A: ~A" manner printed)

    (contains "wrong 0" printed)))

(defun check-cuts (work count)
  "Manners 0 and 4 are random and run so often as asked."
  (let ((results (loop for (manner amount) in (list (list "0" count) '("1" "1") '("2" "1")
                                                    '("3" "1") (list "4" count))
                       collect (check-manner work manner amount))))
    (every #'identity results)))
