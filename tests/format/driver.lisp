;;;; The program that formats many files at once, built from the sources with a page width.

(in-package :run-format)

(defstruct runner
  program
  folder)

(defun build-driver (compiler source folder width)
  (empty-folder folder)
  (copy-source source folder)
  (copy-file (join-path *here* "main.ves") (join-path folder "tools/main.ves"))
  (copy-file (join-path *here* "dump.ves") (join-path folder "tools/dump.ves"))

  (let* ((page (join-path folder "ves/kept/page.ves"))
         (text (read-text page)))
    (write-text page (replace-once text
                                   "width: u32 = 100 $"
                                   (format nil "width: u32 = ~D $" width))))

  (let ((outcome (run-program (list compiler folder) :stack :unlimited)))
    (unless (has-succeeded outcome)
      (error "the driver does not build, exit ~D: ~A"
             (find-shell-code outcome) (outcome-errors outcome))))

  (join-path folder "build/program"))

(defun run-mode (runner mode listing)
  (let ((outcome (run-program (list (runner-program runner) mode listing) :stack :unlimited)))
    (unless (has-succeeded outcome)
      (let ((said (outcome-errors outcome)))
        (error "the driver ended with ~D: ~A"
               (find-shell-code outcome)
               (subseq said (max 0 (- (length said) 2000))))))))

(defun write-listed (place texts)
  "Writes each text and a list of their paths, and gives the path of the list."
  (when (is-folder place)
    (delete-folder place))

  (let ((listing (join-path place "list.txt")))
    (write-text listing (format nil "~{~A~%~}"
                                (loop for (name . text) in texts
                                      for path = (join-path place name)
                                      do (write-text path text)
                                      collect path)))

    listing))

(defun read-made (place texts ending)
  "A table from each name to the file that the driver wrote beside it with this ending."
  (let ((made (make-hash-table :test 'equal)))
    (loop for (name) in texts
          for path = (format nil "~A~A" (join-path place name) ending)
          do (when (is-file path)
               (setf (gethash name made) (read-text path))))

    made))

(defun run-formatter (runner mode texts round-name)
  "Two tables from the name of a text: what it is formatted to, and its tree."
  (let* ((place (join-path (runner-folder runner) round-name))
         (listing (write-listed place texts)))
    (run-mode runner mode listing)

    (values (read-made place texts ".out")
            (read-made place texts ".tree"))))
